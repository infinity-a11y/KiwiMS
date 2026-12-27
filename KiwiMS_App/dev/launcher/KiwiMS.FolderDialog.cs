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
//                                 [--filter <WinForms filter> [--files-only]]
//         KiwiMS.FolderDialog.exe --out <file> --save [--initial <file>] [--title <text>]
//                                 [--filter <WinForms filter>]
//         KiwiMS.FolderDialog.exe --raise <dir>
//         KiwiMS.FolderDialog.exe --selftest
//
// --save asks for a file to write, existing or not; --initial then names the
// proposed one.
//
// --raise puts the Explorer window showing <dir> above the browser, once it is
// there: exit code 0, or 1 when none showed up within 5 s.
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
    void SetFileTypes(uint cFileTypes, [MarshalAs(UnmanagedType.LPArray)] FilterSpec[] rgFilterSpec);
    void SetFileTypeIndex(uint iFileType);
    void GetFileTypeIndex(out uint piFileType);
    void Advise(IFileDialogEvents pfde, out uint pdwCookie);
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

  // Adds our own button to the dialog. Declared only as far as it is used.
  [ComImport, Guid("E6FDD21A-163F-4975-9C8C-A69F1BA37034"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IFileDialogCustomize {
    void EnableOpenDropDown(uint id);
    void AddMenu(uint id, [MarshalAs(UnmanagedType.LPWStr)] string label);
    void AddPushButton(uint id, [MarshalAs(UnmanagedType.LPWStr)] string label);
    void AddComboBox(uint id);
    void AddRadioButtonList(uint id);
    void AddCheckButton(uint id, [MarshalAs(UnmanagedType.LPWStr)] string label, bool isChecked);
    void AddEditBox(uint id, [MarshalAs(UnmanagedType.LPWStr)] string text);
    void AddSeparator(uint id);
    void AddText(uint id, [MarshalAs(UnmanagedType.LPWStr)] string text);
    void SetControlLabel(uint id, [MarshalAs(UnmanagedType.LPWStr)] string label);
    void GetControlState(uint id, out uint state);
  }

  [ComImport, Guid("973510DB-7D7F-452B-8975-74A85828D354"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IFileDialogEvents {
    void OnFileOk(IntPtr pfd);
    void OnFolderChanging(IntPtr pfd, IntPtr psiFolder);
    void OnFolderChange(IntPtr pfd);
    void OnSelectionChange(IntPtr pfd);
    void OnShareViolation(IntPtr pfd, IntPtr psi, out uint response);
    void OnTypeChange(IntPtr pfd);
    void OnOverwrite(IntPtr pfd, IntPtr psi, out uint response);
  }

  // Queried by the dialog from the object passed to Advise().
  [ComImport, Guid("36116642-D713-4B97-9B83-7484A9D00433"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IFileDialogControlEvents {
    void OnItemSelected(IntPtr pfdc, uint idCtl, uint idItem);
    void OnButtonClicked(IntPtr pfdc, uint idCtl);
    void OnCheckButtonToggled(IntPtr pfdc, uint idCtl, bool isChecked);
    void OnControlActivating(IntPtr pfdc, uint idCtl);
  }

  // Hands out the dialog's file list.
  [ComImport, Guid("6D5140C1-7436-11CE-8034-00AA006009FA"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IComServiceProvider {
    void QueryService(ref Guid service, ref Guid riid, out IFolderView view);
  }

  // That list. Declared only as far as it is used.
  [ComImport, Guid("CDE725B0-CCC9-4519-917E-325D72FAB4CE"),
   InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
  public interface IFolderView {
    void GetCurrentViewMode(out uint mode);
    void SetCurrentViewMode(uint mode);
    void GetFolder(ref Guid riid, out IntPtr ppv);
    void Item(int index, out IntPtr ppidl);
    void ItemCount(uint flags, out int count);
  }

  [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
  public struct FilterSpec {
    [MarshalAs(UnmanagedType.LPWStr)] public string Name;
    [MarshalAs(UnmanagedType.LPWStr)] public string Spec;
  }

  [ComImport, Guid("DC1C5A9C-E88A-4DDE-A5A1-60F82A20AEF7")]
  public class FileOpenDialogRCW { }

  // The "Select Folder" button. A file dialog has no way to choose a folder:
  // Open on a highlighted folder navigates into it.
  public class SelectFolderButton : IFileDialogEvents, IFileDialogControlEvents {
    public const uint Id = 1;
    readonly IFileOpenDialog dlg;
    public string Folder;   // the chosen folder, null until the button is used

    public SelectFolderButton(IFileOpenDialog dialog) { dlg = dialog; }

    public void OnButtonClicked(IntPtr pfdc, uint idCtl) {
      if (idCtl != Id) return;
      try { Folder = FolderDialog.FolderToSelect(dlg); } catch { }
      if (Folder != null) { dlg.Close(0); return; }
      // Never a guess: another folder would queue other samples than asked for
      System.Windows.Forms.MessageBox.Show(
        "No folder on a drive or network share is selected. Open the folder and try again.",
        "Select Folder");
    }

    public void OnFileOk(IntPtr pfd) { }
    public void OnFolderChanging(IntPtr pfd, IntPtr psiFolder) { }
    public void OnFolderChange(IntPtr pfd) { }
    public void OnSelectionChange(IntPtr pfd) { }
    public void OnShareViolation(IntPtr pfd, IntPtr psi, out uint response) { response = 0; }
    public void OnTypeChange(IntPtr pfd) { }
    public void OnOverwrite(IntPtr pfd, IntPtr psi, out uint response) { response = 0; }
    public void OnItemSelected(IntPtr pfdc, uint idCtl, uint idItem) { }
    public void OnCheckButtonToggled(IntPtr pfdc, uint idCtl, bool isChecked) { }
    public void OnControlActivating(IntPtr pfdc, uint idCtl) { }
  }

  public static class FolderDialog {

    const uint FOS_PICKFOLDERS      = 0x00000020;
    const uint FOS_FORCEFILESYSTEM  = 0x00000040;
    const uint FOS_PATHMUSTEXIST    = 0x00000800;
    const uint FOS_FILEMUSTEXIST    = 0x00001000;
    const uint FOS_DONTADDTORECENT  = 0x02000000;
    const uint SIGDN_FILESYSPATH    = 0x80058000;
    const uint SFGAO_LINK           = 0x00010000;
    const uint SFGAO_FOLDER         = 0x20000000;
    const uint SVGIO_SELECTION      = 1;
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

    // With a `filter` ("<label>|<patterns>") the dialog lists matching files as
    // well as folders; without one it is the shell's folders-only picker.
    static IFileOpenDialog Create(string initialDir, string title, string filter) {
      var dlg = (IFileOpenDialog)(new FileOpenDialogRCW());
      bool files = !String.IsNullOrEmpty(filter);
      dlg.SetOptions((files ? FOS_FILEMUSTEXIST : FOS_PICKFOLDERS) |
                     FOS_FORCEFILESYSTEM | FOS_PATHMUSTEXIST | FOS_DONTADDTORECENT);
      if (files) {
        string[] f = filter.Split('|');
        dlg.SetFileTypes(1, new[] { new FilterSpec { Name = f[0], Spec = f[1] } });
      }
      if (!String.IsNullOrEmpty(title)) dlg.SetTitle(title);

      // A starting folder is a convenience, never a reason to fail: a saved
      // path may sit on a share that is gone since it was saved.
      if (!String.IsNullOrEmpty(initialDir)) {
        try {
          // The last pick may have been a single file
          if (File.Exists(initialDir)) initialDir = Path.GetDirectoryName(initialDir);
          var iid = typeof(IShellItem).GUID;
          object item;
          SHCreateItemFromParsingName(initialDir, IntPtr.Zero, ref iid, out item);
          dlg.SetFolder((IShellItem)item);
        } catch { }
      }
      return dlg;
    }

    static SelectFolderButton AddSelectFolder(IFileOpenDialog dlg, out uint cookie) {
      ((IFileDialogCustomize)dlg).AddPushButton(SelectFolderButton.Id, "Select Folder");
      var button = new SelectFolderButton(dlg);
      dlg.Advise(button, out cookie);
      return button;
    }

    static string PathOf(IShellItem item) {
      IntPtr pszPath;
      item.GetDisplayName(SIGDN_FILESYSPATH, out pszPath);
      try { return Marshal.PtrToStringUni(pszPath); }
      finally { Marshal.FreeCoTaskMem(pszPath); }
    }

    // The highlighted (or typed) folder, else the one that is open. Null when
    // that is not a folder on disk, or something else was clearly meant.
    public static string FolderToSelect(IFileOpenDialog dlg) {
      IShellItem item = null;
      string typed;
      IFolderView view;
      int highlighted;
      try { dlg.GetCurrentSelection(out item); } catch { }
      dlg.GetFileName(out typed);
      Guid iid = typeof(IFolderView).GUID;
      ((IComServiceProvider)dlg).QueryService(ref iid, ref iid, out view);
      view.ItemCount(SVGIO_SELECTION, out highlighted);

      // GetCurrentSelection() goes on returning a folder after it is deselected,
      // so with nothing highlighted it only counts if it is what was typed.
      if (item != null && (highlighted > 0 || !String.IsNullOrEmpty(typed) &&
          PathOf(item).TrimEnd('\\').EndsWith(typed.TrimEnd('\\'),
                                              StringComparison.OrdinalIgnoreCase))) {
        uint attribs;
        item.GetAttributes(SFGAO_FOLDER | SFGAO_LINK, out attribs);
        if ((attribs & SFGAO_FOLDER) != 0) return PathOf(item);
        if ((attribs & SFGAO_LINK) != 0) return null;   // a shortcut
      } else if (typed != null && typed.IndexOfAny(new[] { '\\', '/' }) >= 0) {
        return null;   // a typed path that does not exist
      }
      dlg.GetFolder(out item);
      return PathOf(item);
    }

    // Checks the vtable layouts without opening a window.
    public static bool SelfTest() {
      uint opts, state, cookie;
      var dlg = Create(null, "selftest", null);
      dlg.GetOptions(out opts);
      Marshal.ReleaseComObject(dlg);
      if ((opts & FOS_PICKFOLDERS) == 0) return false;

      dlg = Create(null, "selftest", "Test|*.a;*.b");
      dlg.GetOptions(out opts);
      AddSelectFolder(dlg, out cookie);
      ((IFileDialogCustomize)dlg).GetControlState(SelectFolderButton.Id, out state);
      dlg.Unadvise(cookie);
      return (opts & FOS_PICKFOLDERS) == 0 && state == 3 &&   // enabled | visible
             dlg is IComServiceProvider;
    }

    // The chosen folder - or file, when there is a filter - or null when
    // cancelled. `filesOnly` leaves the Select Folder button out.
    public static string Show(string initialDir, string title, string filter,
                              bool filesOnly, IntPtr owner) {
      var dlg = Create(initialDir, title, filter);
      SelectFolderButton button = null;
      uint cookie = 0;
      try {
        if (!String.IsNullOrEmpty(filter) && !filesOnly) button = AddSelectFolder(dlg, out cookie);
        int hr = dlg.Show(owner);
        if (button != null && button.Folder != null) return button.Folder;
        if (hr == ERROR_CANCELLED) return null;
        if (hr != 0) throw Marshal.GetExceptionForHR(hr);

        IShellItem res;
        dlg.GetResult(out res);
        return PathOf(res);
      } finally {
        if (button != null) dlg.Unadvise(cookie);
        Marshal.ReleaseComObject(dlg);
      }
    }
  }

  public static class ExplorerWindow {

    [DllImport("user32.dll")] static extern bool IsIconic(IntPtr hWnd);
    [DllImport("user32.dll")] static extern bool ShowWindow(IntPtr hWnd, int nCmdShow);
    [DllImport("user32.dll")] static extern bool SetWindowPos(
      IntPtr hWnd, IntPtr after, int X, int Y, int cx, int cy, uint flags);

    const int SW_SHOWNOACTIVATE = 4;
    const uint SWP_NOSIZE = 0x0001, SWP_NOMOVE = 0x0002, SWP_NOACTIVATE = 0x0010;
    static readonly IntPtr HWND_TOPMOST = new IntPtr(-1), HWND_NOTOPMOST = new IntPtr(-2);

    static string Normal(string path) {
      return Path.GetFullPath(path).TrimEnd('\\');
    }

    static IntPtr Find(string dir) {
      dynamic shell = Activator.CreateInstance(Type.GetTypeFromProgID("Shell.Application"));
      foreach (dynamic w in shell.Windows()) {
        // Throws for windows that show no folder on disk, or are just closing
        try {
          string path = w.Document.Folder.Self.Path;
          if (String.Equals(Normal(path), dir, StringComparison.OrdinalIgnoreCase)) {
            return new IntPtr(Convert.ToInt64(w.HWND));
          }
        } catch { }
      }
      return IntPtr.Zero;
    }

    // Windows lets a background process neither activate a window nor pass the
    // focus on, but it may make one topmost. Topmost for a moment only: the
    // window ends up above the browser and behaves like any other from then on.
    public static bool Raise(string dir) {
      dir = Normal(dir);
      for (int i = 0; i < 50; i++) {
        IntPtr h = Find(dir);
        if (h != IntPtr.Zero) {
          if (IsIconic(h)) ShowWindow(h, SW_SHOWNOACTIVATE);
          const uint flags = SWP_NOSIZE | SWP_NOMOVE | SWP_NOACTIVATE;
          return SetWindowPos(h, HWND_TOPMOST, 0, 0, 0, 0, flags) &&
                 SetWindowPos(h, HWND_NOTOPMOST, 0, 0, 0, 0, flags);
        }
        System.Threading.Thread.Sleep(100);
      }
      return false;
    }
  }

  static class Program {

    [STAThread]
    static int Main(string[] args) {
      string outFile = null, initialDir = null, title = "Select folder";
      string filter = null;
      bool selfTest = false, filesOnly = false, save = false;
      for (int i = 0; i < args.Length; i++) {
        string a = args[i];
        if (a == "--selftest") { selfTest = true; }
        else if (a == "--files-only") { filesOnly = true; }
        else if (a == "--save") { save = true; }
        else if (i + 1 < args.Length && a == "--raise") {
          try { return ExplorerWindow.Raise(args[i + 1]) ? 0 : 1; } catch { return 1; }
        }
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
        result = Pick(initialDir, title, filter, filesOnly, save);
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

    // Without a question for an existing file: a run adds to its database, which
    // the sidebar and the start dialog say.
    static string SaveAs(string initial, string title, string filter, Form owner) {
      using (var dlg = new SaveFileDialog()) {
        dlg.Title = title;
        dlg.Filter = filter;
        dlg.OverwritePrompt = false;
        if (!String.IsNullOrEmpty(initial)) {
          dlg.InitialDirectory = Path.GetDirectoryName(initial);
          dlg.FileName = Path.GetFileName(initial);
        }
        return dlg.ShowDialog(owner) == DialogResult.OK ? dlg.FileName : null;
      }
    }

    // Started by a background process while the browser has focus, so the
    // dialog needs an owner that is itself topmost, or it opens behind the
    // browser. The owner is invisible through Opacity, centred, never parked
    // off-screen or hidden: the dialog may position itself relative to it.
    static string Pick(string initialDir, string title, string filter, bool filesOnly,
                       bool save) {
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
          if (save) return SaveAs(initialDir, title, filter, anchor);
          try {
            return FolderDialog.Show(initialDir, title, filter, filesOnly, anchor.Handle);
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
