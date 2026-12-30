# A stand-in for msconvert.exe that behaves as the word in mode.txt next to it
# says. On Windows a real .exe (compiled with the C# compiler every Windows
# has), elsewhere a shell script, so the same tests run on both.

stub_cs <- '
using System; using System.IO; using System.Text; using System.Threading;
class Stub {
  static int Main(string[] a) {
    string dir = AppDomain.CurrentDomain.BaseDirectory;
    string mode = File.ReadAllText(Path.Combine(dir, "mode.txt")).Trim();
    if (mode == "dotnet") {
      Console.Error.WriteLine("You must install or update .NET to run this application.");
      return -2147450730;
    }
    if (mode == "hang") Thread.Sleep(600000);
    if (Array.IndexOf(a, "--help") >= 0) { Console.WriteLine("Usage: msconvert"); return 0; }
    // Several at a time write this one, only the tests of one read it
    try { File.WriteAllLines(Path.Combine(dir, "args.txt"), a); } catch (IOException) { }
    File.AppendAllText(Path.Combine(dir, "starts.txt"), "x\\n");
    int named = Array.IndexOf(a, "--outfile"), listed = Array.IndexOf(a, "--filelist");
    string o = a[Array.IndexOf(a, "-o") + 1], f = named < 0 ? "run 1.mzML" : a[named + 1];
    string head = "<?xml version=\\"1.0\\"?><mzML><!--" + new string((char)120, 200) + "-->";
    string body = "<run><spectrumList count=\\"" + (mode == "zero" ? "0" : "2") + "\\">";
    string end = mode == "partial" ? "" : "</spectrumList></run></mzML>\\n";
    if (listed >= 0) {
      int failed = 0;
      foreach (string p in File.ReadAllLines(a[listed + 1])) {
        Console.WriteLine("processing file: " + p);
        string name = Path.GetFileNameWithoutExtension(p);
        if (name == "crash") return 9;
        if (name == "bad" || mode == "late") { failed++; continue; }
        if (name == "odd") Console.Error.WriteLine("warning: odd");
        File.WriteAllText(Path.Combine(o, name + ".mzML"), head + body + end);
      }
      return failed;
    }
    if (mode == "vendor") {
      Console.Error.WriteLine("[VendorSdkLoader] could not supply \'MassLynxRaw\' from the Waters vendor SDK: x");
      return 1;
    }
    if (mode == "bytes") { 
      Stream s = Console.OpenStandardError(); s.Write(new byte[] {0xFC, 0x20, 0xE4, 10}, 0, 4); return 3;
    }
    if (mode == "silent") return 0;
    if (mode == "warns") Console.Error.WriteLine("warning: unverified writer version");
    if (mode == "several") File.WriteAllText(Path.Combine(o, "run 2.mzML"), head + body + end);
    File.WriteAllText(Path.Combine(o, f), head + body + end);
    return mode == "late" ? 1 : 0;
  }
}'

stub_sh <- c(
  "#!/bin/sh",
  "PATH=/usr/bin:/bin",
  "dir=$(dirname \"$0\"); mode=$(cat \"$dir/mode.txt\")",
  "if [ $mode = dotnet ]; then echo 'You must install or update .NET to run this application.' >&2; exit 150; fi",
  "if [ $mode = hang ]; then sleep 600; fi",
  "for x in \"$@\"; do [ \"$x\" = --help ] && { echo 'Usage: msconvert'; exit 0; }; done",
  "printf '%s\\n' \"$@\" > \"$dir/args.txt\"",
  "echo x >> \"$dir/starts.txt\"",
  "write() { printf '<?xml version=\"1.0\"?><mzML><!--%0200d--><run><spectrumList count=\"%s\">%s\\n' 0 $n \"$end\" > \"$1\"; }",
  "n=2; [ $mode = zero ] && n=0",
  "end='</spectrumList></run></mzML>'; [ $mode = partial ] && end=",
  "f='run 1.mzML'; l=",
  "while [ $# -gt 1 ]; do [ \"$1\" = -o ] && o=$2; [ \"$1\" = --outfile ] && f=$2; [ \"$1\" = --filelist ] && l=$2; shift; done",
  "if [ -n \"$l\" ]; then",
  "  failed=0",
  "  while read -r p; do",
  "    echo \"processing file: $p\"; b=${p##*/}; b=${b%.*}",
  "    [ \"$b\" = crash ] && exit 9",
  "    [ \"$b\" = bad -o $mode = late ] && { failed=$((failed+1)); continue; }",
  "    [ \"$b\" = odd ] && echo 'warning: odd' >&2",
  "    write \"$o/$b.mzML\"",
  "  done < \"$l\"",
  "  exit $failed",
  "fi",
  "case $mode in",
  "vendor) echo \"[VendorSdkLoader] could not supply 'MassLynxRaw' from the Waters vendor SDK: x\" >&2; exit 1;;",
  "bytes) printf '\\374 \\344\\n' >&2; exit 3;;",
  "silent) exit 0;;",
  "warns) echo 'warning: unverified writer version' >&2;;",
  "several) cp \"$0\" \"$o/run 2.mzML\";;",
  "esac",
  "write \"$o/$f\"",
  "[ $mode = late ] && exit 1; exit 0"
)

# The compiled stand-in, once per test session
stub_exe <- function() {
  exe <- file.path(tempdir(), "converter-stub", "msconvert.exe")
  if (file.exists(exe)) {
    return(exe)
  }
  dir.create(dirname(exe), showWarnings = FALSE)
  if (.Platform$OS.type != "windows") {
    writeLines(stub_sh, exe)
    Sys.chmod(exe)
    return(exe)
  }
  source <- file.path(dirname(exe), "stub.cs")
  writeLines(stub_cs, source)
  csc <- file.path(
    Sys.getenv("SystemRoot"), "Microsoft.NET", "Framework64", "v4.0.30319", "csc.exe"
  )
  processx::run(csc, c(
    "/nologo", "/platform:x64", paste0("/out:", normalizePath(exe, mustWork = FALSE)),
    normalizePath(source)
  ))
  exe
}

# put_stub(): the stand-in in a folder, in a mode; returns the .exe ----
put_stub <- function(dir, mode = "ok") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  exe <- file.path(dir, "msconvert.exe")
  file.copy(stub_exe(), exe, overwrite = TRUE)
  Sys.chmod(exe)
  writeLines(mode, file.path(dir, "mode.txt"))
  exe
}
