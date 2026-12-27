# app/logic/select_folder.ps1
#
# Shows the native Windows folder picker and writes the chosen path to -OutFile.
# With -Filter it lists matching files as well as folders, so a single sample
# file can be chosen too; -FilesOnly then leaves the Select Folder button out.
# With -Save it asks for a file to write; -InitialDir is then the proposed file.
#
# This exists because shinyFiles walks the directory tree in the R process:
# traverseDirs() calls dir_ls() plus a dir.exists() stat on every entry, for
# every expanded node, on every click - and R is single threaded, so that walk
# blocks the whole Shiny app, not just the picker. On a corporate machine with
# redirected profile folders or mapped shares, each of those stats is a network
# round trip and the app appears to hang.
#
# The shell dialog does none of that in our process: it enumerates lazily, only
# for the node actually being opened, with the shell's own caching and timeouts
# for offline shares. R just waits for a path to appear in a file.
#
# Protocol: writes two lines to -OutFile - "OK" plus the path, or "CANCEL" on
# its own. Written to a sibling .part file and renamed, so a reader that polls
# for the file never observes a half written one.

param(
    [Parameter(Mandatory = $true)][string]$OutFile,
    [string]$InitialDir = '',
    [string]$Title = 'Select folder',
    [string]$Filter = '',
    [switch]$FilesOnly,
    [switch]$Save,
    [switch]$SelfTest
)

$ErrorActionPreference = 'Stop'

Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing

# The Vista-era common item dialog (the one with a path bar, Quick Access and
# type-ahead), rather than WinForms' FolderBrowserDialog, which is the old
# SHBrowseForFolder tree with no way to paste a UNC path. Declaring the COM
# interfaces by hand is the price of not depending on the WindowsAPICodePack.
# Every method must stay listed in vtable order even where unused, hence the
# members below that are never called.
#
# Add-Type compiles C# on the fly, which an AppLocker or WDAC policy can refuse
# - plausible on exactly the locked-down corporate machines this change is for.
# So treat the modern dialog as an upgrade, not a requirement, and fall back to
# WinForms' FolderBrowserDialog, which lives in a pre-compiled framework
# assembly and needs no compiler. $HaveModern records which one we got.
$HaveModern = $false
try {
    if (-not ('KiwiMS.FolderDialog' -as [type])) {
        Add-Type -Language CSharp `
            -ReferencedAssemblies System.Windows.Forms, System.Drawing `
            -TypeDefinition @'
using System;
using System.IO;
using System.Runtime.InteropServices;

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

    // The dialog is the enabled popup owned by our anchor, so it can be found
    // without enumerating every window on the desktop.
    //
    // Centring has to be done by hand: the shell restores the position and size
    // the dialog last had (per user, in the registry), and the owner window is
    // only a hint it may ignore entirely. A KiwiMS user who once dragged it into
    // a corner - or who inherited a stale position from a different monitor
    // layout - would otherwise keep getting it there.
    public static bool CenterOwnedDialog(IntPtr owner) {
      IntPtr dlg = GetWindow(owner, GW_ENABLEDPOPUP);
      if (dlg == IntPtr.Zero || dlg == owner) return false;

      RECT r;
      if (!GetWindowRect(dlg, out r)) return false;
      int w = r.Right - r.Left, h = r.Bottom - r.Top;
      if (w <= 0 || h <= 0) return false;

      // WorkingArea, not Bounds: never centre underneath the taskbar. Clamped so
      // a dialog larger than the monitor still has its title bar reachable.
      var area = System.Windows.Forms.Screen.FromHandle(owner).WorkingArea;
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
}
'@
    }
    $HaveModern = [KiwiMS.FolderDialog]::SelfTest()
}
catch {
    $HaveModern = $false
}

if ($SelfTest) {
    if ($HaveModern) { Write-Output 'SELFTEST OK (modern)'; exit 0 }
    Write-Output 'SELFTEST OK (legacy fallback only)'; exit 2
}

# Written by a background process while the browser has focus, so the dialog
# needs an owner that is itself topmost or it opens behind the browser window -
# which would look exactly like the freeze this replaces.
#
# The owner is made invisible with Opacity, NOT by parking it off-screen and not
# by hiding it: the common item dialog can position itself relative to its owner,
# so an owner at (-2000,-2000) or one hidden via the child's STARTUPINFO risks
# putting the dialog somewhere the user cannot see it - indistinguishable from
# "the dialog never opened". Centred and fully transparent is safe either way.
$anchor = New-Object System.Windows.Forms.Form
$anchor.TopMost = $true
$anchor.ShowInTaskbar = $false
$anchor.FormBorderStyle = 'None'
$anchor.Size = New-Object System.Drawing.Size(1, 1)
$anchor.StartPosition = 'CenterScreen'
$anchor.Opacity = 0

# Both dialogs below are modal and run their own message loop on this thread,
# and that loop dispatches WM_TIMER - so a WinForms timer started here keeps
# ticking while the dialog is up. That is the only opening we get to reposition
# it: the call to show it does not return until the user is finished.
$state = [pscustomobject]@{ Done = $false; Ticks = 0 }
$timer = New-Object System.Windows.Forms.Timer
$timer.Interval = 40
$timer.Add_Tick({
        $state.Ticks++
        if ($state.Done -or $state.Ticks -gt 125) {
            # ~5s. The dialog is normally found on the first tick; giving up
            # keeps a shell that never opened one from spinning forever.
            $timer.Stop()
            return
        }
        if ([KiwiMS.FolderDialog]::CenterOwnedDialog($anchor.Handle)) {
            $state.Done = $true
            $timer.Stop()
        }
    })

$result = $null
try {
    $anchor.Show()
    $anchor.Activate()
    # Covers both branches: either dialog is an owned popup of the anchor.
    $timer.Start()

    if ($Save) {
        $sfd = New-Object System.Windows.Forms.SaveFileDialog
        try {
            $sfd.Title = $Title
            $sfd.Filter = $Filter
            # A run adds to an existing database, which the app says
            $sfd.OverwritePrompt = $false
            if ($InitialDir) {
                $sfd.InitialDirectory = [System.IO.Path]::GetDirectoryName($InitialDir)
                $sfd.FileName = [System.IO.Path]::GetFileName($InitialDir)
            }
            if ($sfd.ShowDialog($anchor) -eq [System.Windows.Forms.DialogResult]::OK) {
                $result = $sfd.FileName
            }
        }
        finally { $sfd.Dispose() }
    }
    elseif ($HaveModern) {
        $result = [KiwiMS.FolderDialog]::Show($InitialDir, $Title, $Filter, $FilesOnly, $anchor.Handle)
    }
    elseif ($FilesOnly) {
        $ofd = New-Object System.Windows.Forms.OpenFileDialog
        try {
            $ofd.Title = $Title
            $ofd.Filter = $Filter
            if ($InitialDir -and (Test-Path -LiteralPath $InitialDir -PathType Container)) {
                $ofd.InitialDirectory = $InitialDir
            }
            if ($ofd.ShowDialog($anchor) -eq [System.Windows.Forms.DialogResult]::OK) {
                $result = $ofd.FileName
            }
        }
        finally { $ofd.Dispose() }
    }
    else {
        # SHBrowseForFolder under the hood: an older tree-style picker, but still
        # the shell's own, so it stays lazy per node and never blocks R. It lists
        # no files, so with -Filter only folders can be chosen here.
        $fbd = New-Object System.Windows.Forms.FolderBrowserDialog
        try {
            $fbd.Description = $Title
            $fbd.ShowNewFolderButton = $true
            if ($InitialDir -and (Test-Path -LiteralPath $InitialDir)) {
                $fbd.SelectedPath = $InitialDir
            }
            if ($fbd.ShowDialog($anchor) -eq [System.Windows.Forms.DialogResult]::OK) {
                $result = $fbd.SelectedPath
            }
        }
        finally { $fbd.Dispose() }
    }
}
finally {
    $timer.Stop()
    $timer.Dispose()
    $anchor.Close()
    $anchor.Dispose()
}

$payload = if ([string]::IsNullOrEmpty($result)) { "CANCEL`n" } else { "OK`n$result`n" }

# UTF-8 without BOM: paths routinely carry umlauts here, and the R side reads
# this with encoding="UTF-8", which does not strip a BOM.
$part = "$OutFile.part"
[System.IO.File]::WriteAllText($part, $payload, (New-Object System.Text.UTF8Encoding($false)))
[System.IO.File]::Move($part, $OutFile)
