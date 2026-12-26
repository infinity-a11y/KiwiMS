// KiwiMS launcher (KiwiMS.exe)
//
// Starts the app: R-Portable runs the Shiny app in the background, the default
// browser opens once it listens, and this console window stays open while the
// app runs - closing it stops KiwiMS. Compiled by dev\build-launcher.ps1 with
// the C# compiler of the .NET Framework that every Windows 10/11 ships
// (csc.exe), so building it needs nothing installed.
//
// It replaces the PowerShell launcher (dev\launch.ps1) that ps2exe compiled
// into KiwiMS.exe. An exe that unpacks a PowerShell script and runs it in
// memory is a pattern security software treats as suspicious, and every R,
// Python and UniDec process of KiwiMS is its child. This is a plain program
// doing the same steps: the same log lines, files, environment and messages,
// so the app, the support package and the installer notice no difference.
//
// Written for C# 5 (the compiler of .NET Framework 4.x): no string
// interpolation, no ?. operator.

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Reflection;
using System.Security.AccessControl;
using System.Security.Principal;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;

[assembly: AssemblyTitle("KiwiMS Launch")]
[assembly: AssemblyDescription("KiwiMS Launch")]
[assembly: AssemblyProduct("KiwiMS")]
[assembly: AssemblyCopyright("Marian Freisleben")]

namespace KiwiMS
{
    internal static class Launcher
    {
        static readonly Encoding Utf8 = new UTF8Encoding(false);

        static string appRoot;
        static string logDirectory;
        static string logFile;
        static string urlFile;
        // Number of browser pages connected to the running app, written by
        // the app (main.R) to the path it is handed in KIWIMS_SESSION_FILE
        static string sessionFile;
        static string sessionDir;
        static string sessionLauncherLog;
        static bool headless;
        static Mutex instanceMutex;
        static string version = "unknown";

        [STAThread]
        static int Main(string[] args)
        {
            //-----------------------------#
            // Initialization
            //-----------------------------#
            appRoot = AppDomain.CurrentDomain.BaseDirectory.TrimEnd('\\');
            Directory.SetCurrentDirectory(appRoot);
            try { Console.OutputEncoding = Utf8; } catch { }

            // Version from the single source of truth. Never a hard-coded
            // fallback - a stale literal is worse than admitting the file is
            // missing.
            string versionPath = Path.Combine(appRoot, @"resources\version.txt");
            if (File.Exists(versionPath))
            {
                foreach (string line in File.ReadAllLines(versionPath))
                {
                    Match m = Regex.Match(line, @"^\s*version\s*=(.*)$");
                    if (m.Success) { version = m.Groups[1].Value.Trim(); break; }
                }
            }

            headless = args.Contains("--headless");

            Host("");
            Host("██╗  ██╗ ██╗            ██╗  ███╗   ███╗  ██████╗ ", ConsoleColor.DarkGreen);
            Host("██║ ██╔╝ ╚═╝            ╚═╝  ████╗ ████║ ██╔════╝ ", ConsoleColor.DarkGreen);
            Host("█████╔╝  ██╗ ██╗    ██╗ ██╗  ██╔████╔██║ ╚█████╗  ", ConsoleColor.DarkGreen);
            Host("██╔═██╗  ██║ ██║ █╗ ██║ ██║  ██║╚██╔╝██║  ╚═══██╗ ", ConsoleColor.DarkGreen);
            Host("██║  ██╗ ██║ ╚███╔███╔╝ ██║  ██║ ╚═╝ ██║ ██████╔╝ ", ConsoleColor.DarkGreen);
            Host("╚═╝  ╚═╝ ╚═╝  ╚══╝╚══╝  ╚═╝  ╚═╝     ╚═╝ ╚═════╝  ", ConsoleColor.DarkGreen);
            Host("");
            Host("---------------------------------------------------", ConsoleColor.DarkGray);
            Host("         Welcome to KiwiMS (" + version + ")          ", ConsoleColor.White);
            Host("---------------------------------------------------", ConsoleColor.DarkGray);

            //-----------------------------#
            // Path & Log Configuration
            //-----------------------------#
            logDirectory = Path.Combine(
                Environment.GetEnvironmentVariable("LOCALAPPDATA") ?? "", "KiwiMS");
            logFile = Path.Combine(logDirectory, "launch.log");
            urlFile = Path.Combine(logDirectory, "current_url.txt");
            sessionFile = Path.Combine(logDirectory, "active_sessions.txt");
            Directory.CreateDirectory(logDirectory);

            // Appending forever would grow without bound, so keep the tail.
            try
            {
                if (File.Exists(logFile) && new FileInfo(logFile).Length > 1024 * 1024)
                {
                    string[] tail = File.ReadAllLines(logFile);
                    File.WriteAllLines(logFile, tail.Skip(Math.Max(0, tail.Length - 500)), Utf8);
                }
            }
            catch { }

            LaunchLog("INFO: Launcher initialized (portable), version " + version + ".");

            //-----------------------------#
            // Single Instance Guard
            //-----------------------------#
            // Two launchers would race each other for the console logs and the
            // browser, so a second launch hands the user back to the app that
            // is already running. "Local\" rather than "Global\": one app per
            // interactive session, and a Global object needs
            // SeCreateGlobalPrivilege, which a standard user does not hold.
            // Headless launches are exempt - a manual debugging entry point.
            if (!headless)
            {
                bool created = true;
                // The installer keys off this same mutex (setup_script.iss,
                // AppMutex) to refuse an install while KiwiMS is running. The
                // default DACL grants only the creating user and SYSTEM, so a
                // Setup elevated with a *different* administrator account gets
                // ACCESS_DENIED from OpenMutex and reads it as "not running";
                // granting Users the synchronize right makes it readable.
                MutexSecurity acl = new MutexSecurity();
                acl.AddAccessRule(new MutexAccessRule(
                    new SecurityIdentifier(WellKnownSidType.BuiltinUsersSid, null),
                    MutexRights.Synchronize | MutexRights.ReadPermissions,
                    AccessControlType.Allow));
                acl.AddAccessRule(new MutexAccessRule(
                    WindowsIdentity.GetCurrent().User,
                    MutexRights.FullControl,
                    AccessControlType.Allow));
                try
                {
                    instanceMutex = new Mutex(true, @"Local\KiwiMS_Launcher", out created, acl);
                }
                catch (Exception ex)
                {
                    // Only the two ways an *existing* lock keeps us out: an
                    // instance of an older build holding it with the default
                    // DACL, or a holder at a different privilege level (an
                    // elevated start keeps a standard user out of its
                    // objects); or a kernel object of that name that is not a
                    // mutex. All mean a second launch, so fall through to the
                    // report below instead of throwing. Anything else is a
                    // real fault and must stay visible - swallowing it would
                    // tell the user to close a window that is not there, with
                    // no way to ever start.
                    if (!(ex is UnauthorizedAccessException ||
                          ex is WaitHandleCannotBeOpenedException)) throw;
                    LaunchLog("INFO: Instance lock not accessible (" + ex.Message + ").");
                    created = false;
                    instanceMutex = null;
                }
                if (!created)
                {
                    LaunchLog("INFO: Refused to start - another instance already holds the lock.");
                    string[] running = Lines(urlFile);
                    string runningUrl = running.Length > 0 ? running[0] : null;
                    // The lock holder records which installation it belongs to
                    // in the URL file (location and version, lines 2 and 3; a
                    // launcher before this one wrote the URL alone). A
                    // mismatch, or a missing version, means an instance of
                    // another, usually older, KiwiMS is still running - an
                    // upgrade installed over a running app, then started. Its
                    // URL serves the old version, so sending the user there
                    // would quietly hand them back what they just replaced.
                    string runningRoot = running.Length > 1 ? running[1] : null;
                    string runningVersion = running.Length > 2 ? running[2] : null;
                    bool otherInstall = runningVersion == null ||
                        !string.Equals(runningRoot, appRoot, StringComparison.OrdinalIgnoreCase) ||
                        runningVersion != version;
                    // The app keeps running when the browser drops its
                    // connection (a tab put to sleep, standby), so it can be up
                    // with no page open. Then there is no tab to switch to, and
                    // opening one is what the user wants. Otherwise no second
                    // tab: two identical tabs look like two copies running.
                    string openPages = FirstLine(sessionFile);

                    Host("");
                    if (!string.IsNullOrEmpty(runningUrl) && otherInstall)
                    {
                        LaunchLog("INFO: Running instance is a different installation (" +
                            (runningRoot ?? "unknown location") + ", version " +
                            (runningVersion ?? "before " + version) + ").");
                        Host("Another version of KiwiMS (" +
                            (runningVersion ?? "older") + ") is still running.", ConsoleColor.Yellow);
                        Host("Close its window, then start KiwiMS (" + version + ") again.",
                            ConsoleColor.Yellow);
                        Host("  still running: " + runningUrl, ConsoleColor.Gray);
                    }
                    else if (!string.IsNullOrEmpty(runningUrl) && openPages == "0")
                    {
                        LaunchLog("INFO: Instance running without an open page - opening " + runningUrl);
                        Host("KiwiMS is already running - opening it in your browser:", ConsoleColor.Yellow);
                        Host("  " + runningUrl, ConsoleColor.Gray);
                        OpenUrl(runningUrl);
                    }
                    else if (!string.IsNullOrEmpty(runningUrl))
                    {
                        Host("KiwiMS is already running - switch to its browser tab:", ConsoleColor.Yellow);
                        Host("  " + runningUrl, ConsoleColor.Gray);
                    }
                    else
                    {
                        // No URL yet means the other instance is still starting up.
                        Host("KiwiMS is already starting up in another window.", ConsoleColor.Yellow);
                        Host("Give it a moment - the browser will open by itself.", ConsoleColor.Yellow);
                    }

                    if (instanceMutex != null) instanceMutex.Dispose();
                    instanceMutex = null;
                    Thread.Sleep(4000);
                    return 0;
                }
            }

            try
            {
                return Run();
            }
            finally
            {
                ReleaseInstance();
            }
        }

        // Gives up the single-instance lock and the files that go with it.
        // Both belong to the lock holder only: a headless run never writes the
        // URL file, so it must not delete the interactive instance's copy.
        // Called on exit, and before a failed start waits for Enter - a
        // window left open on an error must not make the next launch report
        // KiwiMS as already running.
        static void ReleaseInstance()
        {
            if (instanceMutex == null) return;
            // The URL is only meaningful while this process is alive; left
            // behind it would send the next launch to a dead port.
            TryDelete(urlFile);
            TryDelete(sessionFile);
            try { instanceMutex.ReleaseMutex(); } catch { }
            instanceMutex.Dispose();
            instanceMutex = null;
        }

        static int Run()
        {
            // Local Engine Paths. R-Portable\bin\Rscript.exe is only a stub that
            // starts cmd.exe /c, which starts bin\x64\Rscript.exe: two extra
            // processes, one of them a command shell, between KiwiMS.exe and R
            // - the sort of chain security software looks at twice. The app
            // itself already starts R from bin\x64 (R.home("bin")), so the
            // launcher does too; the stub only if x64 is missing.
            string rscript = Path.Combine(appRoot, @"R-Portable\bin\x64\Rscript.exe");
            if (!File.Exists(rscript))
            {
                rscript = Path.Combine(appRoot, @"R-Portable\bin\Rscript.exe");
            }
            string localPython = Path.Combine(appRoot, @"env_kiwims\python.exe");

            if (!File.Exists(rscript))
            {
                string errorMsg = "ERROR: R-Portable not found at " + rscript;
                LaunchLog(errorMsg);
                Host(errorMsg, ConsoleColor.Red);
                if (!headless) Pause();
                return 1;
            }

            //-----------------------------#
            // Environment Setup & Launch
            //-----------------------------#
            Host("Initializing environment...", ConsoleColor.Yellow);

            string appLog = null;
            Process rProcess = null;
            string appUrl = null;
            StreamWriter outWriter = null;
            StreamWriter errWriter = null;
            try
            {
                LaunchLog("INFO: Launching via R-Portable: " + rscript);

                // Set by this process for R and everything R starts, as the
                // PowerShell launcher set them for itself
                Environment.SetEnvironmentVariable("R_HOME", Path.Combine(appRoot, "R-Portable"));
                Environment.SetEnvironmentVariable("PYTHONHOME", null);
                Environment.SetEnvironmentVariable("RETICULATE_PYTHON", localPython);
                // Prevent renv from auto-snapshotting on startup
                Environment.SetEnvironmentVariable("RENV_CONFIG_AUTO_SNAPSHOT", "FALSE");
                // An installed KiwiMS has a frozen library, so renv's
                // consistency check can only confirm what the installer wrote;
                // it costs ~3 s of the launch.
                Environment.SetEnvironmentVariable("RENV_CONFIG_SYNCHRONIZED_CHECK", "FALSE");
                // Never build the system-library sandbox (the project
                // .Renviron sets this too; repeated so a damaged install still
                // starts quickly).
                Environment.SetEnvironmentVariable("RENV_CONFIG_SANDBOX_ENABLED", "FALSE");
                // Only the lock holder's app reports its open pages; a headless
                // run must not overwrite the count of the interactive instance
                if (!headless)
                {
                    TryDelete(sessionFile);
                    Environment.SetEnvironmentVariable("KIWIMS_SESSION_FILE", sessionFile);
                }

                // Every start logs into a session folder of its own (see
                // app/logic/logging.R): <log folder>\<date>\KiwiMS_<date>_id<n>.
                // The launcher makes it, as it opens the console logs before R
                // starts.
                string logRoot = Path.Combine(logDirectory, "logs");
                string today = DateTime.Now.ToString("yyyy-MM-dd");
                Random random = new Random();
                do
                {
                    int sessionId = random.Next(1000, 10000);
                    string sessionName = "KiwiMS_" + today + "_id" + sessionId;
                    sessionDir = Path.Combine(Path.Combine(logRoot, today), sessionName);
                } while (Directory.Exists(sessionDir) || File.Exists(sessionDir + ".log"));
                Directory.CreateDirectory(sessionDir);
                sessionLauncherLog = Path.Combine(sessionDir, "launcher.log");
                Environment.SetEnvironmentVariable("KIWIMS_SESSION_DIR", sessionDir);
                LaunchLog("INFO: Session folder " + sessionDir);

                // R's console, in the session folder. R sends its messages,
                // warnings and errors to its output, so console.log has all of
                // it in order; console_stderr.log gets only what bypasses R's
                // console (native code, a hard crash).
                appLog = Path.Combine(sessionDir, "console.log");
                string appErrLog = Path.Combine(sessionDir, "console_stderr.log");
                outWriter = OpenShared(appLog);
                errWriter = OpenShared(appErrLog);
                Environment.SetEnvironmentVariable("KIWIMS_APP_LOG", appLog);
                Environment.SetEnvironmentVariable("KIWIMS_APP_ERR_LOG", appErrLog);

                CleanOldLogs(logRoot);

                // Timed so launch.log records where a slow start went. The
                // first launch after an install is the slowest: Windows
                // Defender scans every R and Python binary the first time it
                // is opened.
                Stopwatch startupTimer = Stopwatch.StartNew();

                // R's own messages in English, whatever the language of
                // Windows: the logs read the same on every machine, and the
                // Help dialog recognises an error in them.
                Environment.SetEnvironmentVariable("LANGUAGE", "en");

                // R in the background, in this console window. Its output is
                // copied line by line to the console logs - which is also
                // where the "Listening on" line is found, without reading the
                // file back.
                const string shinyCmd =
                    "sink(stdout(), type = 'message'); shiny::runApp('app.R', launch.browser = FALSE)";
                ProcessStartInfo psi = new ProcessStartInfo(rscript,
                    "--no-save --no-restore -e \"" + shinyCmd + "\"");
                psi.WorkingDirectory = appRoot;
                psi.UseShellExecute = false;
                psi.CreateNoWindow = false;
                psi.RedirectStandardOutput = true;
                psi.RedirectStandardError = true;
                psi.StandardOutputEncoding = Utf8;
                psi.StandardErrorEncoding = Utf8;

                Regex listening = new Regex(@"Listening on (http://\S+)");
                object urlLock = new object();
                string foundUrl = null;
                // One handler per stream: each copies its lines to its log and
                // looks for the URL. A stream's lines arrive one at a time.
                Func<StreamWriter, DataReceivedEventHandler> handler = w => (s, e) =>
                {
                    if (e.Data == null) return;
                    try { w.WriteLine(e.Data); } catch { }
                    Match m = listening.Match(e.Data);
                    if (m.Success)
                    {
                        lock (urlLock) { if (foundUrl == null) foundUrl = m.Groups[1].Value; }
                    }
                };
                rProcess = new Process();
                rProcess.StartInfo = psi;
                rProcess.OutputDataReceived += handler(outWriter);
                rProcess.ErrorDataReceived += handler(errWriter);
                rProcess.Start();
                rProcess.BeginOutputReadLine();
                rProcess.BeginErrorReadLine();

                LaunchLog("INFO: R process started (PID " + rProcess.Id + ")");

                if (!headless)
                {
                    Host("Waiting for app to start...", ConsoleColor.Yellow);
                    // A normal start takes ~10 s, the first one after an
                    // install up to ~80 s on a fresh VM; 300 s leaves headroom
                    // for a slower machine.
                    const double maxWait = 300;
                    double elapsed = 0;
                    bool hintShown = false;
                    while (elapsed < maxWait && appUrl == null)
                    {
                        Thread.Sleep(500);
                        elapsed += 0.5;
                        // Nothing else moves on screen during a slow start, so
                        // say why before it starts to look hung.
                        if (!hintShown && elapsed >= 15)
                        {
                            Host("The first start after installing or updating KiwiMS can take a minute or two", ConsoleColor.DarkGray);
                            Host("while Windows checks the program files. Later starts are much faster.", ConsoleColor.DarkGray);
                            hintShown = true;
                        }
                        lock (urlLock) { appUrl = foundUrl; }
                        if (appUrl == null && rProcess.HasExited)
                        {
                            rProcess.WaitForExit();
                            lock (urlLock) { appUrl = foundUrl; }
                            if (appUrl == null)
                            {
                                throw new Exception("R process exited unexpectedly (code " +
                                    rProcess.ExitCode + "). See: " + appLog);
                            }
                        }
                    }

                    if (appUrl != null)
                    {
                        LaunchLog("INFO: App listening at " + appUrl + " after " +
                            Math.Round(startupTimer.Elapsed.TotalSeconds, 1)
                                .ToString(System.Globalization.CultureInfo.CurrentCulture) + " s");

                        // Record the live URL so a second launch can reopen
                        // this instance instead of starting a rival one, with
                        // the installation behind it so that launch can tell
                        // whether it would be reopening its own version.
                        File.WriteAllLines(urlFile, new[] { appUrl, appRoot, version }, Utf8);

                        Host("Opening browser: " + appUrl, ConsoleColor.Green);
                        OpenUrl(appUrl);

                        PrewarmPython(localPython);
                    }
                    else
                    {
                        LaunchLog("WARN: App URL not detected within " + maxWait + " s. Check: " + appLog);
                        Host("");
                        Host("KiwiMS did not start within " + Math.Round(maxWait / 60) +
                            " minutes, so no browser was opened.", ConsoleColor.Yellow);
                        Host("On some computers, security software slows the start down this much.", ConsoleColor.Yellow);
                        // The app cannot make its own support package without a
                        // page, so pack this start's logs here
                        ShowSupportPackage(NewSupportPackage());
                    }
                }

                Host("App is running. Close this window to stop the application.", ConsoleColor.Green);
                rProcess.WaitForExit();
                // Exit code 0: clean shutdown (e.g. the user closed the
                // browser tab; a connection the browser dropped on its own
                // leaves the app running).
                if (rProcess.ExitCode != 0 && appUrl == null)
                {
                    throw new Exception("R process exited with code " + rProcess.ExitCode +
                        ". See: " + appLog);
                }
                return 0;
            }
            catch (Exception ex)
            {
                LaunchLog("CRITICAL ERROR: " + ex.Message);
                // Before the logs are packed and Enter is waited for: R left
                // running would hold its port and files, and nothing would
                // show the user that it still runs
                StopTree(rProcess);
                Host("");
                Host("FAILED TO START", ConsoleColor.Red);
                Host("Error: " + ex.Message);
                Host("Detailed logs: " + logFile);
                // The app's support package needs the app; without it the
                // launcher packs the logs itself
                ShowSupportPackage(NewSupportPackage());
                if (!headless) Pause();
                return 1;
            }
            finally
            {
                if (outWriter != null) outWriter.Dispose();
                if (errWriter != null) errWriter.Dispose();
            }
        }

        // Stops R and everything it started: Rscript.exe runs R in a child
        // process, so killing the one we hold alone would leave R running.
        // taskkill /T takes the tree, as setup\warmup.ps1 does. Only for a
        // start that failed - one that is merely slow keeps its R (Run()).
        internal static void StopTree(Process p)
        {
            if (p == null) return;
            try
            {
                // Throws when the process never started
                if (p.HasExited) return;
                ProcessStartInfo psi = new ProcessStartInfo(
                    Path.Combine(Environment.SystemDirectory, "taskkill.exe"),
                    "/PID " + p.Id + " /T /F");
                psi.UseShellExecute = false;
                psi.CreateNoWindow = true;
                using (Process kill = Process.Start(psi)) kill.WaitForExit(10000);
                if (!p.WaitForExit(5000)) p.Kill();
                LaunchLog("INFO: R process stopped (PID " + p.Id + ")");
            }
            catch (Exception ex)
            {
                LaunchLog("WARN: R process not stopped: " + ex.Message);
            }
        }

        // Warm the Python side while the user is still choosing files: the
        // first deconvolution worker otherwise pays for Defender's first scan
        // of the environment and the one-off user caches all at once. Started
        // after the browser opens, and detached, so it does not compete with
        // R's own start. python.exe needs the conda DLL directories on PATH to
        // import the compiled extensions (else 0xC06D007E); set for this
        // child only.
        static void PrewarmPython(string localPython)
        {
            if (!File.Exists(localPython)) return;
            try
            {
                string envRoot = Path.GetDirectoryName(localPython);
                ProcessStartInfo psi = new ProcessStartInfo(localPython, "-W ignore -c \"import unidec\"");
                psi.UseShellExecute = false;
                psi.CreateNoWindow = true;
                psi.WorkingDirectory = appRoot;
                psi.EnvironmentVariables["PATH"] = envRoot + ";" + Path.Combine(envRoot, @"Library\bin") +
                    ";" + (Environment.GetEnvironmentVariable("PATH") ?? "");
                psi.EnvironmentVariables["PYTHONNOUSERSITE"] = "1";
                Process.Start(psi).Dispose();
                LaunchLog("INFO: Python pre-warm started.");
            }
            catch (Exception ex)
            {
                LaunchLog("WARN: Python pre-warm not started: " + ex.Message);
            }
        }

        // The console logs grow with every deconvolution, so only the ten
        // newest sessions keep theirs; the session logs themselves stay.
        // Console logs of the earlier layout (one pair per launcher PID in the
        // KiwiMS folder) and its deconvolution logs are dropped two weeks
        // after an update.
        static void CleanOldLogs(string logRoot)
        {
            try
            {
                if (Directory.Exists(logRoot))
                {
                    IEnumerable<DirectoryInfo> sessions = new DirectoryInfo(logRoot)
                        .GetDirectories()
                        .SelectMany(d => SafeDirs(d, "KiwiMS_*_id*"))
                        .OrderByDescending(d => d.CreationTime)
                        .Skip(10);
                    foreach (DirectoryInfo d in sessions)
                    {
                        foreach (FileInfo f in SafeFiles(d, "console*.log"))
                        {
                            try { f.Delete(); } catch { }
                        }
                    }
                }
            }
            catch { }

            try
            {
                Regex legacy = new Regex(
                    @"^(app_(output|error)_\d+\.log|deconvolution\.log|last_cluster_log\.txt)$");
                DateTime cutoff = DateTime.Now.AddDays(-14);
                foreach (FileInfo f in new DirectoryInfo(logDirectory).GetFiles())
                {
                    if (legacy.IsMatch(f.Name) && f.LastWriteTime < cutoff)
                    {
                        try { f.Delete(); } catch { }
                    }
                }
            }
            catch { }
        }

        // Packs this start's logs into one ZIP for the user to send with a
        // report, for a start that never reached the app, where the app's own
        // support package cannot be made: this start's session folder, the
        // shared launch log and the installer's log. R may still be running
        // and writing its console logs, so each file is copied with
        // read-write sharing into a staging folder first, the account and
        // computer name masked. Returns the ZIP's path, or null.
        static string NewSupportPackage()
        {
            string staging = Path.Combine(Path.GetTempPath(),
                "kiwims_support_" + Guid.NewGuid().ToString("N"));
            try
            {
                List<string> sources = new List<string>();
                if (sessionDir != null && Directory.Exists(sessionDir))
                {
                    sources.AddRange(Directory.GetFiles(sessionDir));
                }
                foreach (string f in new[] { logFile, Path.Combine(logDirectory, "kiwims_setup.log") })
                {
                    if (File.Exists(f)) sources.Add(f);
                }
                if (sources.Count == 0) return null;

                Directory.CreateDirectory(staging);
                foreach (string src in sources)
                {
                    using (FileStream input = new FileStream(src, FileMode.Open, FileAccess.Read,
                        FileShare.ReadWrite | FileShare.Delete))
                    using (StreamReader reader = new StreamReader(input, Utf8, true))
                    using (StreamWriter output = new StreamWriter(
                        Path.Combine(staging, Path.GetFileName(src)), false, Utf8))
                    {
                        string line;
                        while ((line = reader.ReadLine()) != null) output.WriteLine(MaskIdentity(line));
                    }
                }

                string zip = Path.Combine(logDirectory,
                    "KiwiMS_support_" + DateTime.Now.ToString("yyyy-MM-dd_HHmm") + ".zip");
                if (File.Exists(zip)) File.Delete(zip);
                ZipFile.CreateFromDirectory(staging, zip);
                LaunchLog("INFO: Support package written: " + zip);
                return zip;
            }
            catch (Exception ex)
            {
                LaunchLog("WARN: Support package not written: " + ex.Message);
                return null;
            }
            finally
            {
                try { if (Directory.Exists(staging)) Directory.Delete(staging, true); } catch { }
            }
        }

        // The same masking as the app's support package (mask_identity() in
        // app\logic\support_bundle.R): the profile folder in paths, then the
        // names as words of their own.
        internal static string MaskIdentity(string line)
        {
            line = Regex.Replace(line, @"([\\/]Users[\\/]+)[^\\/:*?""<>|]+(?=[\\/])",
                "$1<account>", RegexOptions.IgnoreCase);
            string[,] names =
            {
                { Environment.UserName, "<account>" },
                { Environment.MachineName, "<computer>" },
                { Environment.UserDomainName, "<domain>" }
            };
            for (int i = 0; i < names.GetLength(0); i++)
            {
                if (names[i, 0].Length < 3) continue;
                line = Regex.Replace(line, @"(?<![\p{L}\p{N}])" + Regex.Escape(names[i, 0]) +
                    @"(?![\p{L}\p{N}])", names[i, 1], RegexOptions.IgnoreCase);
            }
            return line;
        }

        static void ShowSupportPackage(string zip)
        {
            if (zip == null) return;
            Host("");
            Host("Please send this file along with your report:", ConsoleColor.Yellow);
            Host("  " + zip, ConsoleColor.Gray);
            Host("It holds the logs of this start and of the installation. They name folders on", ConsoleColor.DarkGray);
            Host("this computer; your account and computer name are replaced by placeholders.", ConsoleColor.DarkGray);
        }

        // launch.log is shared by every instance, so lines are appended and
        // tagged with the launcher PID. Once this start has its session
        // folder, its lines go to launcher.log there too.
        static void LaunchLog(string message)
        {
            string line = DateTime.Now.ToString() + " - [" + Process.GetCurrentProcess().Id + "] " +
                message + Environment.NewLine;
            AppendShared(logFile, line);
            if (sessionLauncherLog != null) AppendShared(sessionLauncherLog, line);
        }

        static void AppendShared(string path, string text)
        {
            try
            {
                using (FileStream fs = new FileStream(path, FileMode.Append, FileAccess.Write,
                    FileShare.ReadWrite | FileShare.Delete))
                {
                    byte[] bytes = Utf8.GetBytes(text);
                    fs.Write(bytes, 0, bytes.Length);
                }
            }
            catch { }
        }

        // A console log this process writes while R runs, readable (and
        // copyable into a support package) by anyone meanwhile
        static StreamWriter OpenShared(string path)
        {
            FileStream fs = new FileStream(path, FileMode.Create, FileAccess.Write,
                FileShare.ReadWrite | FileShare.Delete);
            StreamWriter w = new StreamWriter(fs, Utf8);
            w.AutoFlush = true;
            return w;
        }

        // The default browser, through the shell, as Start-Process <url> did
        static void OpenUrl(string url)
        {
            try
            {
                ProcessStartInfo psi = new ProcessStartInfo(url);
                psi.UseShellExecute = true;
                Process p = Process.Start(psi);
                if (p != null) p.Dispose();
            }
            catch (Exception ex)
            {
                LaunchLog("WARN: Browser not opened: " + ex.Message);
                Host("Could not open the browser. Open this address yourself: " + url, ConsoleColor.Yellow);
            }
        }

        // The whole file, trimmed, sharing it with the instance that wrote it
        static string[] Lines(string path)
        {
            try
            {
                if (!File.Exists(path)) return new string[0];
                List<string> lines = new List<string>();
                using (StreamReader r = new StreamReader(new FileStream(path, FileMode.Open,
                    FileAccess.Read, FileShare.ReadWrite | FileShare.Delete), Utf8, true))
                {
                    string line;
                    while ((line = r.ReadLine()) != null) lines.Add(line.Trim());
                }
                return lines.ToArray();
            }
            catch { return new string[0]; }
        }

        static string FirstLine(string path)
        {
            try
            {
                if (!File.Exists(path)) return null;
                using (StreamReader r = new StreamReader(new FileStream(path, FileMode.Open,
                    FileAccess.Read, FileShare.ReadWrite | FileShare.Delete), Utf8, true))
                {
                    string line = r.ReadLine();
                    return line == null ? null : line.Trim();
                }
            }
            catch { return null; }
        }

        static IEnumerable<DirectoryInfo> SafeDirs(DirectoryInfo d, string pattern)
        {
            try { return d.GetDirectories(pattern); }
            catch { return new DirectoryInfo[0]; }
        }

        static IEnumerable<FileInfo> SafeFiles(DirectoryInfo d, string pattern)
        {
            try { return d.GetFiles(pattern); }
            catch { return new FileInfo[0]; }
        }

        static void TryDelete(string path)
        {
            try { if (File.Exists(path)) File.Delete(path); } catch { }
        }

        // Only after a failed start, which no longer holds the lock while the
        // message is read
        static void Pause()
        {
            ReleaseInstance();
            Console.Write("Press Enter to continue...: ");
            Console.ReadLine();
        }

        static void Host(string text)
        {
            Console.WriteLine(text);
        }

        static void Host(string text, ConsoleColor color)
        {
            Console.ForegroundColor = color;
            Console.WriteLine(text);
            Console.ResetColor();
        }
    }
}
