// dev/launcher/KiwiMS.FolderDialog.cs
//
// KiwiMS.FolderDialog.exe: shows the native Windows folder picker and writes
// the chosen path to a file. Compiled once by dev\build-launcher.ps1 (csc.exe,
// .NET Framework 4, C# 5) and shipped next to KiwiMS.exe.
//
// It replaces app\logic\select_folder.ps1 as the first choice of
// app\logic\folder_picker.R. The script started powershell.exe and compiled
// the COM interop below with Add-Type on every click, which took one to three
// seconds before the dialog appeared; and PowerShell compiling and loading C#
// at run time is a pattern security software inspects closely (AMSI) and that
// AppLocker/WDAC policies can refuse. This exe opens in a fraction of a second.
// The script stays as the fallback for when the exe is missing (dev mode
// before a build).
//
// Usage:  KiwiMS.FolderDialog.exe --out <file> [--initial <dir>] [--title <text>]
//                                 [--filter <WinForms filter>]
//         KiwiMS.FolderDialog.exe --selftest
//
// Protocol (unchanged from the script): writes two lines to <file> - "OK" plus
// the path, or "CANCEL" on its own - UTF-8 without BOM, to a sibling .part
// file that is then renamed, so a reader polling for the file never sees a
// half-written one. Exit code 0; 1 on bad arguments or a failure to write.

using System;
using System.IO;
using System.Runtime.InteropServices;
using System.Text;
using System.Windows.Forms;

namespace KiwiMS {

  [ComImport, Guid("43826D1E-E718-42EE-BC55-A1E261C37BFE"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IShellItem {
    void BindToHandler(IntPtr pbc, ref Guid bhid, ref Guid riid, out IntPtr ppv);
    void GetParent(out IShellItem ppsi);
    void GetDisplayName(uint sigdnName, out IntPtr ppszName);
    void GetAttributes(uint sfgaoMask, out uint psfgaoAttribs);
    void Compare(IShellItem psi, uint hint, out int piOrder);
  }

  // The Vista-era common item dialog (path bar, Quick Access, type-ahead, UNC
  // paths), rather than WinForms' FolderBrowserDialog, the old tree. Every
  // method must stay listed in vtable order even where unused.
  [ComImport, Guid("42F85136-DB7E-439C-85F1-E4075D135FC8"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IFileOpenDialog {
    [PreserveSig] int Show(IntPtr parent);
    void SetFileTypes(uint cFileTypes, IntPtr rgFilterSpec);
    void SetFileTypeIndex(uint iFileType);
    void GetFileTypeIndex(out uint piFileType);
    void Advise(IntPtr pfde, out uint pdwCookie);
    void Unadvise(uint dwCookie);
    void SetOptions(uint fos);
    void GetOptions(out uint pfos);
    void SetDefaultFolder(IShellItem psi);
    void SetFolder(IShellItem psi);
    void GetFolder(out IShellItem ppsi);
    void GetCurrentSelection(out IShellItem ppsi);
    void SetFileName([MarshalAs(UnmanagedType.LPWStr)] string pszName);
    void GetFileName([MarshalAs(UnmanagedType.LPWStr)] out string pszName);
    void SetTitle([MarshalAs(UnmanagedType.LPWStr)] string pszTitle);
    void SetOkButtonLabel([MarshalAs(UnmanagedType.LPWStr)] string pszText);
    void SetFileNameLabel([MarshalAs(UnmanagedType.LPWStr)] string pszLabel);
    void GetResult(out IShellItem ppsi);
    void AddPlace(IShellItem psi, int fdap);
    void SetDefaultExtension([MarshalAs(UnmanagedType.LPWStr)] string pszExt);
    void Close(int hr);
    void SetClientGuid(ref Guid guid);
    void ClearClientData();
    void SetFilter(IntPtr pFilter);
    void GetResults(out IntPtr ppenum);
    void GetSelectedItems(out IntPtr ppsai);
  }

  [ComImport, Guid("DC1C5A9C-E88A-4DDE-A5A1-60F82A20AEF7")]
  public class FileOpenDialogRCW { }

  public static class FolderDialog {

    const uint FOS_PICKFOLDERS      = 0x00000020;
    const uint FOS_FORCEFILESYSTEM  = 0x00000040;
    const uint FOS_PATHMUSTEXIST    = 0x00000800;
    const uint FOS_DONTADDTORECENT  = 0x02000000;
    const uint SIGDN_FILESYSPATH    = 0x80058000;
    const int  ERROR_CANCELLED      = unchecked((int)0x800704C7);

    [DllImport("shell32.dll", CharSet = CharSet.Unicode, PreserveSig = false)]
    static extern void SHCreateItemFromParsingName(
      [MarshalAs(UnmanagedType.LPWStr)] string pszPath, IntPtr pbc,
      ref Guid riid, [MarshalAs(UnmanagedType.Interface)] out object ppv);

    public struct RECT { public int Left, Top, Right, Bottom; }

    [DllImport("user32.dll")] static extern IntPtr GetWindow(IntPtr hWnd, uint uCmd);
    [DllImport("user32.dll")] static extern bool GetWindowRect(IntPtr hWnd, out RECT r);
    [DllImport("user32.dll")] static extern bool SetWindowPos(
      IntPtr hWnd, IntPtr after, int X, int Y, int cx, int cy, uint flags);

    const uint GW_ENABLEDPOPUP = 6;
    const uint SWP_NOSIZE = 0x0001, SWP_NOZORDER = 0x0004, SWP_NOACTIVATE = 0x0010;

    // The dialog is the enabled popup owned by our anchor. Centred by hand:
    // the shell restores the position the dialog last had (per user), and the
    // owner is only a hint, so a dialog once dragged into a corner, or onto a
    // monitor that is gone, would keep opening there.
    public static bool CenterOwnedDialog(IntPtr owner) {
      IntPtr dlg = GetWindow(owner, GW_ENABLEDPOPUP);
      if (dlg == IntPtr.Zero || dlg == owner) return false;

      RECT r;
      if (!GetWindowRect(dlg, out r)) return false;
      int w = r.Right - r.Left, h = r.Bottom - r.Top;
      if (w <= 0 || h <= 0) return false;

      // WorkingArea, not Bounds: never under the taskbar. Clamped so a dialog
      // larger than the monitor keeps its title bar reachable.
      var area = Screen.FromHandle(owner).WorkingArea;
      int x = Math.Max(area.Left, area.Left + (area.Width - w) / 2);
      int y = Math.Max(area.Top, area.Top + (area.Height - h) / 2);

      return SetWindowPos(dlg, IntPtr.Zero, x, y, 0, 0,
                          SWP_NOSIZE | SWP_NOZORDER | SWP_NOACTIVATE);
    }

    static IFileOpenDialog Create(string initialDir, string title) {
      var dlg = (IFileOpenDialog)(new FileOpenDialogRCW());
      dlg.SetOptions(FOS_PICKFOLDERS | FOS_FORCEFILESYSTEM |
                     FOS_PATHMUSTEXIST | FOS_DONTADDTORECENT);
      if (!String.IsNullOrEmpty(title)) dlg.SetTitle(title);

      // A starting folder is a convenience, never a reason to fail: a saved
      // path may sit on a share that is gone since it was saved.
      if (!String.IsNullOrEmpty(initialDir)) {
        try {
          var iid = typeof(IShellItem).GUID;
          object item;
          SHCreateItemFromParsingName(initialDir, IntPtr.Zero, ref iid, out item);
          dlg.SetFolder((IShellItem)item);
        } catch { }
      }
      return dlg;
    }

    // Checks the vtable layout without opening a window.
    public static bool SelfTest() {
      var dlg = Create(null, "selftest");
      uint opts;
      dlg.GetOptions(out opts);
      Marshal.ReleaseComObject(dlg);
      return (opts & FOS_PICKFOLDERS) != 0;
    }

    // What stands in the file-name box of the file-and-folder dialog below.
    // The common item dialog has no "files or folders" mode: either it picks
    // folders and shows no files at all, or it picks files. So the file dialog
    // is opened with a name that cannot exist, and accepting it in a folder
    // means "this folder" - the name is stripped back to its directory in
    // ShowFilesAndFolders(). Nothing is ever created.
    const string FolderSentinel = "Select this folder";

    // Files matching `filter` plus folders, for picking a single sample.
    // Returns an existing file, the folder the user accepted, or null.
    public static string ShowFilesAndFolders(
        string initialDir, string title, string filter, IWin32Window owner) {
      using (var ofd = new OpenFileDialog()) {
        ofd.Title = title;
        ofd.Filter = filter;
        ofd.Multiselect = false;
        // The sentinel is not a file, so neither check may run; the directory
        // it sits in is still required to exist.
        ofd.CheckFileExists = false;
        ofd.ValidateNames = false;
        ofd.CheckPathExists = true;
        ofd.FileName = FolderSentinel;
        ofd.RestoreDirectory = true;
        if (!String.IsNullOrEmpty(initialDir)) {
          try {
            if (Directory.Exists(initialDir)) ofd.InitialDirectory = initialDir;
          } catch { }
        }

        if (ofd.ShowDialog(owner) != DialogResult.OK) return null;

        string picked = ofd.FileName;
        if (String.IsNullOrEmpty(picked)) return null;
        if (File.Exists(picked)) return picked;
        // A folder named outright - typed, or left in the box by the shell.
        if (Directory.Exists(picked)) return picked;

        // Only the placeholder means "this folder". Anything else that does
        // not exist is a typo or a file that moved; falling back to its
        // directory would silently queue every sample in that directory
        // instead of the one asked for, so cancel and let the user retry.
        string dir;
        try {
          if (!String.Equals(Path.GetFileName(picked), FolderSentinel,
                             StringComparison.OrdinalIgnoreCase)) return null;
          dir = Path.GetDirectoryName(picked);
        } catch { return null; }
        return (!String.IsNullOrEmpty(dir) && Directory.Exists(dir)) ? dir : null;
      }
    }

    // The chosen folder, or null when cancelled.
    public static string Show(string initialDir, string title, IntPtr owner) {
      var dlg = Create(initialDir, title);
      try {
        int hr = dlg.Show(owner);
        if (hr == ERROR_CANCELLED) return null;
        if (hr != 0) throw Marshal.GetExceptionForHR(hr);

        IShellItem res;
        dlg.GetResult(out res);
        IntPtr pszPath;
        res.GetDisplayName(SIGDN_FILESYSPATH, out pszPath);
        try {
          return Marshal.PtrToStringUni(pszPath);
        } finally {
          Marshal.FreeCoTaskMem(pszPath);
          Marshal.ReleaseComObject(res);
        }
      } finally {
        Marshal.ReleaseComObject(dlg);
      }
    }
  }

  static class Program {

    [STAThread]
    static int Main(string[] args) {
      string outFile = null, initialDir = null, title = "Select folder";
      string filter = null;
      bool selfTest = false;
      for (int i = 0; i < args.Length; i++) {
        string a = args[i];
        if (a == "--selftest") { selfTest = true; }
        else if (i + 1 < args.Length && a == "--out") { outFile = args[++i]; }
        else if (i + 1 < args.Length && a == "--initial") { initialDir = args[++i]; }
        else if (i + 1 < args.Length && a == "--title") { title = args[++i]; }
        else if (i + 1 < args.Length && a == "--filter") { filter = args[++i]; }
      }

      if (selfTest) {
        bool ok;
        try { ok = FolderDialog.SelfTest(); } catch { ok = false; }
        return ok ? 0 : 2;
      }
      if (String.IsNullOrEmpty(outFile)) return 1;

      string result = null;
      try {
        result = Pick(initialDir, title, filter);
      } catch {
        result = null;
      }

      try {
        string payload = String.IsNullOrEmpty(result) ? "CANCEL\n" : "OK\n" + result + "\n";
        string part = outFile + ".part";
        File.WriteAllText(part, payload, new UTF8Encoding(false));
        File.Move(part, outFile);
        return 0;
      } catch {
        return 1;
      }
    }

    // Started by a background process while the browser has focus, so the
    // dialog needs an owner that is itself topmost, or it opens behind the
    // browser. The owner is invisible through Opacity, centred, never parked
    // off-screen or hidden: the dialog may position itself relative to it.
    static string Pick(string initialDir, string title, string filter) {
      Application.EnableVisualStyles();
      using (var anchor = new Form()) {
        anchor.TopMost = true;
        anchor.ShowInTaskbar = false;
        anchor.FormBorderStyle = FormBorderStyle.None;
        anchor.Size = new System.Drawing.Size(1, 1);
        anchor.StartPosition = FormStartPosition.CenterScreen;
        anchor.Opacity = 0;

        // The modal dialog runs its own message loop on this thread, which
        // dispatches WM_TIMER: the only opening to centre it once it is up.
        int ticks = 0;
        bool done = false;
        var timer = new Timer();
        timer.Interval = 40;
        timer.Tick += delegate {
          ticks++;
          if (done || ticks > 125) { timer.Stop(); return; }   // ~5 s
          if (FolderDialog.CenterOwnedDialog(anchor.Handle)) { done = true; timer.Stop(); }
        };

        try {
          anchor.Show();
          anchor.Activate();
          timer.Start();
          // With a filter the caller wants a single file to be selectable as
          // well as a folder (see --filter): that is the file dialog, which
          // lists folders too, not the folder-only common item dialog.
          if (!String.IsNullOrEmpty(filter)) {
            return FolderDialog.ShowFilesAndFolders(initialDir, title, filter, anchor);
          }
          try {
            return FolderDialog.Show(initialDir, title, anchor.Handle);
          } catch (COMException) {
            // The common item dialog is unavailable: the older tree picker,
            // still the shell's own and lazy per node.
            using (var fbd = new FolderBrowserDialog()) {
              fbd.Description = title;
              fbd.ShowNewFolderButton = true;
              if (!String.IsNullOrEmpty(initialDir)) {
                try { if (Directory.Exists(initialDir)) fbd.SelectedPath = initialDir; } catch { }
              }
              return fbd.ShowDialog(anchor) == DialogResult.OK ? fbd.SelectedPath : null;
            }
          }
        } finally {
          timer.Stop();
          timer.Dispose();
          anchor.Close();
        }
      }
    }
  }
}
