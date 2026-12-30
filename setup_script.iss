#define KiwiMSLogFile "{localappdata}\KiwiMS\kiwims_setup.log"

; The app version is read at compile time
#define VersionFilePath AddBackslash(SourcePath) + "KiwiMS_App\resources\version.txt"
#define VersionHandle FileOpen(VersionFilePath)
#if VersionHandle == 0
  #error Cannot open KiwiMS_App\resources\version.txt
#endif
#define VersionLine FileRead(VersionHandle)
#expr FileClose(VersionHandle)
#define AppVer Trim(Copy(VersionLine, Pos("=", VersionLine) + 1, Len(VersionLine)))
#if AppVer == ""
  #error Could not parse a version from KiwiMS_App\resources\version.txt
#endif

#ifdef Sign
  #define SignFlag "signonce"
#else
  #define SignFlag ""
#endif

[Setup]
#ifdef Sign
; Signs Setup and, because SignedUninstaller defaults to yes with it, unins000.exe.
SignTool=kiwims
#endif
AppName=KiwiMS
AppId=KiwiMS
AppVersion={#AppVer}
AppPublisher=Liora Bioinformatics UG
; File properties of the installer itself. The file version must be numeric, so it
; drops the pre-release suffix, as KiwiMS.exe does.
VersionInfoVersion={#Copy(AppVer, 1, Pos("-", AppVer + "-") - 1)}
VersionInfoProductTextVersion={#AppVer}
DefaultDirName={code:GetDefaultDir}
DefaultGroupName=KiwiMS
Compression=lzma2
SolidCompression=yes
OutputDir=.
OutputBaseFilename=KiwiMS-Windows-x86_64
; The payload (R, Python, UniDec) is 64-bit: refuse a 32-bit Windows here
; instead of leaving it with an install that cannot start. x64compatible
; includes Arm64 Windows 11, which runs x64 programs.
;
; Installers up to 0.8.2 ran in 32-bit mode. For an all-users install that
; means another registry view and another {autopf}, which an upgrade has to
; bridge: see GetDefaultDir, GetOtherScopeUninstaller and
; AdoptInstallOf32BitMode in [Code]. Per-user installs share both.
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
SetupIconFile=setup\favicon.ico
UninstallDisplayIcon={app}\favicon.ico
WizardImageFile=setup\kiwims_banner.bmp
WizardSmallImageFile=setup\kiwims_small.bmp
PrivilegesRequired=none
; "dialog" adds Inno's own built-in install-mode page (shown right after
; Welcome, in both English and German - it ships translated). Picking "all
; users" there while unelevated makes Setup silently relaunch itself with a
; UAC prompt and continue in that same admin session; IsAdminInstallMode
; therefore reflects the user's actual choice for the rest of the run. That
; used to not be true here: the previous custom scope page only repainted
; WizardForm.DirEdit.Text, so a "current user" install made from an
; already-elevated shell still landed under HKLM - see GetInstallScope below.
PrivilegesRequiredOverridesAllowed=commandline dialog
WizardStyle=modern
SetupLogging=yes
; A running KiwiMS holds KiwiMS.exe, the R-Portable binaries and the conda
; environment open, so [InstallDelete] and [Files] fail part-way through and
; leave a broken install behind. The launcher already takes a named mutex for
; its single-instance guard (KiwiMS_App\dev\launcher\KiwiMS.Launcher.cs), so
; Setup and the uninstaller key off that same name and stop at the Welcome
; page with Inno's translated "please close it, then click OK" message, which
; re-checks each time the user clicks OK.
;
; The name is unprefixed on purpose: like the launcher's "Local\" it resolves
; in the session namespace, so it is found when Setup runs elevated in the
; user's own session. A "Global\" name would also catch a KiwiMS running in
; another session (fast user switching, RDP) - whose file locks do hold these
; files just as firmly - but creating one needs SeCreateGlobalPrivilege, which
; the standard user the launcher runs as does not have. So the guard covers
; the user's own session only; a second logged-on user running KiwiMS still
; breaks the install, as do processes that outlive the launcher (the detached
; python pre-warm, processx deconvolution workers), which keep the files open
; after the mutex is gone.
;
; Restart Manager stays off: it would have to register the ~50k files of
; env_kiwims and R-Portable to find the same processes the mutex names for
; free, and it kills console processes rather than letting R shut down.
AppMutex=KiwiMS_Launcher
CloseApplications=no
RestartApplications=no

[Languages]
Name: "en"; MessagesFile: "compiler:Default.isl"
Name: "de"; MessagesFile: "compiler:Languages\German.isl"

[Files]
; ignoreversion: without it Setup keeps an installed exe whose version is not
; older. The folder dialog carries no version (0.0.0.0), so it never would be,
; and KiwiMS.exe has the same one for a rebuild or a pre-release (0.8.2-1).
Source: "KiwiMS_App\KiwiMS.exe"; DestDir: "{app}"; Flags: ignoreversion {#SignFlag}
Source: "KiwiMS_App\KiwiMS.FolderDialog.exe"; DestDir: "{app}"; Flags: ignoreversion {#SignFlag}
Source: "KiwiMS_App\env_kiwims\*"; DestDir: "{app}\env_kiwims"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "KiwiMS_App\.Renviron"; DestDir: "{app}";
Source: "KiwiMS_App\.Rprofile"; DestDir: "{app}";
Source: "KiwiMS_App\.renvignore"; DestDir: "{app}";
Source: "KiwiMS_App\app.R"; DestDir: "{app}";
Source: "KiwiMS_App\config.yml"; DestDir: "{app}";
Source: "KiwiMS_App\renv.lock"; DestDir: "{app}";
Source: "KiwiMS_App\renv\*"; DestDir: "{app}\renv"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "KiwiMS_App\rhino.yml"; DestDir: "{app}";
Source: "KiwiMS_App\R-Portable\*"; DestDir: "{app}\R-Portable"; Flags: ignoreversion recursesubdirs createallsubdirs
; app\report holds the report stylesheet and script, which the app reads at run
; time and embeds in the generated HTML. They ship with the rest of app\ rather
; than into the user's Documents: a folder there was created on every install
; even though nobody had asked for a report, and it outlived the uninstall as
; soon as a render had left anything behind it. The report itself is written to
; a temp file and goes wherever the user saves it, so nothing here has to live
; somewhere writable.
Source: "KiwiMS_App\app\*"; DestDir: "{app}\app"; Flags: ignoreversion recursesubdirs createallsubdirs;
Source: "KiwiMS_App\resources\*"; DestDir: "{app}\resources"; Flags: ignoreversion recursesubdirs createallsubdirs;
Source: "setup\favicon.ico"; DestDir: "{app}"; Flags: ignoreversion
Source: "setup\VC_redist.x64.exe"; DestDir: "{tmp}"; Flags: deleteafterinstall
Source: "setup\config.ps1"; DestDir: "{tmp}"; Flags: deleteafterinstall
; Into {app} rather than {tmp}: it runs as the original user, who cannot read an
; elevated Setup's {tmp} when elevation used a different administrator account.
Source: "setup\warmup.ps1"; DestDir: "{app}"; Flags: deleteafterinstall
Source: "LICENSE"; DestDir: "{app}";

[InstallDelete]
; Setup keeps an existing uninstaller built by a newer Inno Setup than its own, which
; left the unsigned one of 0.8.1 in place on an upgrade.
Type: files;          Name: "{app}\unins000.exe"
Type: filesandordirs; Name: "{app}\env_kiwims"
Type: filesandordirs; Name: "{app}\renv"
Type: filesandordirs; Name: "{app}\R-Portable"
Type: filesandordirs; Name: "{app}\app"
Type: filesandordirs; Name: "{app}\resources"
; Up to 0.8.2 an all-users install put its desktop shortcut on the desktop of
; the elevating account; it is on the common desktop now ([Icons])
Type: files; Name: "{userdesktop}\KiwiMS.lnk"; Check: IsAdminInstallMode

[UninstallDelete]
; {app} is whatever folder the user picked, and may hold files of their own, so
; it is not deleted as a whole. These are the folders the installer fills; what
; is added to them later (Python bytecode, caches) is not in the uninstall log.
; The files at the top of {app} are, and go on their own. {app} itself is
; removed in CurUninstallStepChanged if nothing is left in it.
Type: filesandordirs; Name: "{app}\env_kiwims"
Type: filesandordirs; Name: "{app}\renv"
Type: filesandordirs; Name: "{app}\R-Portable"
Type: filesandordirs; Name: "{app}\app"
Type: filesandordirs; Name: "{app}\resources"
; Written by R into its working directory
Type: files;          Name: "{app}\Rplots.pdf"
Type: files;          Name: "{app}\.Rhistory"
; Normally gone after the install (deleteafterinstall)
Type: files;          Name: "{app}\warmup.ps1"
; Shipped until spring 2026, and left by an upgrade from such a version: its
; uninstall log goes with it (AdoptInstallOf32BitMode)
Type: files;          Name: "{app}\update.exe"
Type: files;          Name: "{app}\functions.ps1"
; Everything below is program state the app and the launcher write after the
; install, so none of it is in the uninstall log and none of it would go on its
; own: the per-session log folders (logging.R), the launcher's record of the
; running instance (KiwiMS.Launcher.cs) and the support packages zipped from
; those logs. Leaving them behind also kept the dirifempty below from ever
; firing, so every uninstall left a {localappdata}\KiwiMS tree behind.
; The user's own settings are NOT removed here - see CurUninstallStepChanged,
; which asks first.
Type: filesandordirs; Name: "{localappdata}\KiwiMS\logs"
Type: files;          Name: "{localappdata}\KiwiMS\*.log"
Type: files;          Name: "{localappdata}\KiwiMS\KiwiMS_support_*.zip"
Type: files;          Name: "{localappdata}\KiwiMS\current_url.txt"
Type: files;          Name: "{localappdata}\KiwiMS\active_sessions.txt"
Type: files;          Name: "{localappdata}\KiwiMS\last_cluster_log.txt"
; Written by launchers up to 1.x for the shinyFiles picker roots; nothing reads
; it since the picker became the native shell dialog. Listed so an upgrade from
; such a version does not leave a stray file that blocks the directory removal.
Type: files;          Name: "{localappdata}\KiwiMS\volumes.txt"
; No dirifempty entries here: the whole [UninstallDelete] section is processed
; before the uninstaller deletes the files it installed, and in reverse script
; order among itself - so a dirifempty listed after the entries that empty a
; folder still runs before them, and never fires. The now-empty folders,
; including the Documents ones an install up to 0.8.x left behind, are removed
; in CurUninstallStepChanged.

[CustomMessages]
Description_Launch=Launch KiwiMS
RemoveUserData=Do you also want to remove your KiwiMS settings?%n%nChoose No to keep them for a future installation. Your reports and analysis results are kept either way.
de.RemoveUserData=Möchten Sie auch Ihre KiwiMS-Einstellungen entfernen?%n%nWählen Sie Nein, um sie für eine spätere Installation zu behalten. Ihre Berichte und Analyseergebnisse bleiben in jedem Fall erhalten.
OtherScopeAllUsers=KiwiMS is already installed for all users on this computer.%n%nKeeping both would leave you with two versions and two Start Menu entries, with no way to tell which one you are launching. Remove the existing installation now?%n%nThis needs administrator permission.
OtherScopeCurrUser=KiwiMS is already installed for the current user only.%n%nKeeping both would leave you with two versions and two Start Menu entries, with no way to tell which one you are launching. Remove the existing installation now?
OtherScopeAborted=Setup was cancelled so that the existing KiwiMS installation is left untouched. Uninstall it first, or re-run Setup and choose the same installation type it uses.
OtherScopeFailed=The existing KiwiMS installation could not be removed. Please uninstall KiwiMS from Settings > Apps, then run Setup again.
ConfigFailed=A configuration step of the installation failed (exit code %1), so KiwiMS may not start.%n%nIf it does not, run Setup again, and send this log with your report:%n%2
de.ConfigFailed=Ein Konfigurationsschritt der Installation ist fehlgeschlagen (Exitcode %1). KiwiMS startet möglicherweise nicht.%n%nFühren Sie in diesem Fall das Setup erneut aus und fügen Sie Ihrer Meldung dieses Protokoll bei:%n%2
de.Description_Launch=KiwiMS starten
de.OtherScopeAllUsers=KiwiMS ist auf diesem Computer bereits für alle Benutzer installiert.%n%nBeide Installationen nebeneinander würden zwei Versionen und zwei Startmenü-Einträge bedeuten, ohne erkennen zu können, welche gestartet wird. Soll die vorhandene Installation jetzt entfernt werden?%n%nDafür sind Administratorrechte erforderlich.
de.OtherScopeCurrUser=KiwiMS ist bereits nur für den aktuellen Benutzer installiert.%n%nBeide Installationen nebeneinander würden zwei Versionen und zwei Startmenü-Einträge bedeuten, ohne erkennen zu können, welche gestartet wird. Soll die vorhandene Installation jetzt entfernt werden?
de.OtherScopeAborted=Das Setup wurde abgebrochen, damit die vorhandene KiwiMS-Installation unverändert bleibt. Deinstallieren Sie diese zuerst, oder starten Sie das Setup erneut und wählen Sie denselben Installationstyp.
de.OtherScopeFailed=Die vorhandene KiwiMS-Installation konnte nicht entfernt werden. Bitte deinstallieren Sie KiwiMS über Einstellungen > Apps und starten Sie das Setup erneut.

[Run]
; runasoriginaluser is what postinstall implies already; spelled out because an
; elevated first start would leave the user's data folder, settings and logs
; owned by Administrators. It cannot help a Setup started elevated to begin
; with ("Run as administrator"): there is no other user to go back to then.
Filename: "{app}\KiwiMS.exe"; Description: "{cm:Description_Launch}"; Flags: postinstall skipifsilent shellexec runasoriginaluser;

[Icons]
Name: "{group}\KiwiMS"; Filename: "{app}\KiwiMS.exe"; WorkingDir: "{app}"; IconFilename: "{app}\favicon.ico"
; Follows the install scope like {group}: the common desktop for all users
Name: "{autodesktop}\KiwiMS"; Filename: "{app}\KiwiMS.exe"; WorkingDir: "{app}"; IconFilename: "{app}\favicon.ico"

[Code]
const
  // Inno derives this from AppId. The same subkey is written under HKCU for a
  // per-user install and under HKLM for an all-users one.
  UninstallSubKey = 'Software\Microsoft\Windows\CurrentVersion\Uninstall\KiwiMS_is1';

var
  InstallationFailed: Boolean;

procedure UpdateProgress(Position: Integer);
begin
  if (not WizardSilent) and (WizardForm <> nil) then
    WizardForm.ProgressGauge.Position := Position * WizardForm.ProgressGauge.Max div 100;
end;

procedure UpdateStatus(Msg: string);
begin
  if (not WizardSilent) and (WizardForm <> nil) then
    WizardForm.StatusLabel.Caption := Msg;
end;

// S as a PowerShell single-quoted string, for the paths put into a -Command:
// they hold the Windows account name and the folder the user picked, either of
// which may contain an apostrophe. Doubling is how PowerShell escapes one, and
// it takes the typographic single quotes for apostrophes too.
function PsQuote(const S: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to Length(S) do
  begin
    Result := Result + S[I];
    if (S[I] = Chr(39)) or ((Ord(S[I]) >= $2018) and (Ord(S[I]) <= $201B)) then
      Result := Result + S[I];
  end;
  Result := Chr(39) + Result + Chr(39);
end;

function PathOf(const RegistryValue: string): string;
begin
  Result := RemoveBackslashUnlessRoot(RemoveQuotes(Trim(RegistryValue)));
end;

// The folder offered for a new install. Inno itself offers the previous one
// again on an upgrade, but reads it from the 64-bit registry view, where an
// all-users install made in 32-bit mode (up to 0.8.2) is not. Without this the
// upgrade would go to C:\Program Files beside the old version, whose own
// uninstaller deletes its whole folder, the user's files in it included.
function GetDefaultDir(Param: string): string;
var
  Location: string;
begin
  if IsAdminInstallMode and
     RegQueryStringValue(HKLM32, UninstallSubKey, 'InstallLocation', Location) and
     (Trim(Location) <> '') and DirExists(PathOf(Location)) then
    Result := PathOf(Location)
  else
    Result := ExpandConstant('{autopf}\KiwiMS');
end;

function GetInstallScope(Param: string): string;
begin
  // IsAdminInstallMode is now authoritative for both silent installs (driven
  // by /ALLUSERS or /CURRENTUSER) and interactive ones (driven by Inno's
  // built-in privileges-override page - see PrivilegesRequiredOverridesAllowed
  // above - which self-relaunches Setup elevated when the user picks all
  // users). A hand-tracked SelectedScope variable used to be needed here
  // because the interactive choice never actually changed the process's real
  // elevation state; that gap is what let a "current user" install made from
  // an already-elevated shell silently register itself under HKLM instead of
  // HKCU, with nothing here able to tell.
  if IsAdminInstallMode then Result := 'allusers' else Result := 'currentuser';
end;

function GetLegacyUninstaller(): string;
var
  UninstallString, InstallLocation: string;
begin
  Result := '';
  if not RegQueryStringValue(HKCU, UninstallSubKey, 'InstallLocation', InstallLocation) then
    Exit;
  if CompareText(RemoveBackslashUnlessRoot(RemoveQuotes(Trim(InstallLocation))),
                 ExpandConstant('{localappdata}\KiwiMS')) <> 0 then
    Exit;
  if RegQueryStringValue(HKCU, UninstallSubKey, 'UninstallString', UninstallString) then
    Result := RemoveQuotes(Trim(UninstallString));
end;

// Inno records a per-user install under HKCU and an all-users install under
// HKLM, and treats them as separate products even though they share an AppId.
// Installing one scope therefore leaves the other untouched, with its own Start
// Menu entry: two KiwiMS versions side by side, and no way for the user to tell
// which shortcut launches which.
//
// Which hive Inno actually writes the uninstall entry to is decided entirely
// by IsAdminInstallMode - i.e. whether Setup.exe itself is running elevated -
// NOT by which option the scope page above set. That page only rewrites
// WizardForm.DirEdit.Text; nothing here re-launches Setup elevated. So a
// "current user" install made from an already-elevated shell (as testing the
// all-users path typically requires) can still land under HKLM. A check that
// trusts the scope label to pick a hive would then look in the empty one and
// miss it entirely.
//
// So: check every hive unconditionally, and treat any existing entry whose
// InstallLocation differs from where THIS install is about to write as "the
// other install" - regardless of which scope either one claims to be. A
// matching InstallLocation is a same-scope, same-folder upgrade instead, and
// is left to Inno's normal in-place upgrade handling (and, for one made in
// 32-bit mode, to AdoptInstallOf32BitMode).
//
// OtherUninstallerIn does that for one hive: the uninstaller of the other
// install recorded there, '' without one.
function OtherUninstallerIn(RootKey: Integer; var Location: string): string;
var
  S, OtherLocation: string;
begin
  Result := '';
  if not RegQueryStringValue(RootKey, UninstallSubKey, 'UninstallString', S) then
    Exit;
  OtherLocation := '';
  RegQueryStringValue(RootKey, UninstallSubKey, 'InstallLocation', OtherLocation);
  if CompareText(PathOf(OtherLocation), PathOf(ExpandConstant('{app}'))) = 0 then
    Exit;
  Result := RemoveQuotes(Trim(S));
  Location := OtherLocation;
end;

// Returns the uninstaller for the other install; OtherIsAllUsers reports which
// hive it was actually found in, for the confirmation message.
//
// Setup runs in 64-bit mode, where a plain HKLM is the 64-bit view. All-users
// installs up to 0.8.2 were made in 32-bit mode and are recorded in the 32-bit
// view (WOW6432Node), so both are named explicitly.
function GetOtherScopeUninstaller(var Location: string; var OtherIsAllUsers: Boolean): string;
begin
  Location := '';
  OtherIsAllUsers := False;
  Result := OtherUninstallerIn(HKCU, Location);
  if Result <> '' then Exit;

  Result := OtherUninstallerIn(HKLM64, Location);
  if Result = '' then
    Result := OtherUninstallerIn(HKLM32, Location);
  OtherIsAllUsers := Result <> '';
end;

// Finishes an upgrade over an install made in 32-bit mode (up to 0.8.2) in the
// same folder. Inno keeps the uninstall logs of the two modes apart, so this
// install wrote a log and uninstaller of its own (unins001) instead of adding
// to the old ones. Left in place, the old uninstaller would stay in
// Settings > Apps as a second KiwiMS on an all-users install - and delete this
// one when used - and in {app} as files no uninstall removes. Called after the
// installation, so that one that fails half-way keeps a working uninstaller.
procedure AdoptInstallOf32BitMode();
var
  AppDir, Location, Base: string;
  Header: AnsiString;
  FindRec: TFindRec;
begin
  AppDir := ExpandConstant('{app}');

  if IsAdminInstallMode and
     RegQueryStringValue(HKLM32, UninstallSubKey, 'InstallLocation', Location) and
     (CompareText(PathOf(Location), PathOf(AppDir)) = 0) then
    RegDeleteKeyIncludingSubkeys(HKLM32, UninstallSubKey);

  if FindFirst(AppDir + '\unins???.dat', FindRec) then
  try
    repeat
      // The log starts with its format ("... (b)" in 32-bit mode, "... (b)
      // 64-bit" in 64-bit mode) and the AppId, NUL-padded to 64 and 128
      // bytes. The folder may hold another program's uninstaller.
      if LoadStringFromFile(AppDir + '\' + FindRec.Name, Header) and
         (Copy(Header, 1, 29) = 'Inno Setup Uninstall Log (b)' + #0) and
         (Copy(Header, 65, 7) = 'KiwiMS' + #0) then
      begin
        Base := AppDir + '\' + ChangeFileExt(FindRec.Name, '');
        DeleteFile(Base + '.exe');
        DeleteFile(Base + '.msg');
        DeleteFile(Base + '.dat');
      end;
    until not FindNext(FindRec);
  finally
    FindClose(FindRec);
  end;
end;

// Empty string on success, otherwise a message that aborts the install.
function RemoveOtherScopeInstall(): String;
var
  Uninstaller, Location, Prompt: string;
  OtherIsAllUsers: Boolean;
  ResultCode, Waited: Integer;
begin
  Result := '';
  Uninstaller := GetOtherScopeUninstaller(Location, OtherIsAllUsers);
  if Uninstaller = '' then Exit;

  // A registry entry with no uninstaller behind it is a half-removed install.
  // There is nothing to run and nothing to gain from blocking over it.
  if not FileExists(Uninstaller) then Exit;

  if OtherIsAllUsers then
    Prompt := CustomMessage('OtherScopeAllUsers')
  else
    Prompt := CustomMessage('OtherScopeCurrUser');

  if Location <> '' then
    Prompt := Prompt + #13#10#13#10 + RemoveQuotes(Trim(Location));

  if SuppressibleMsgBox(Prompt, mbConfirmation, MB_YESNO or MB_DEFBUTTON1, IDYES) <> IDYES then
  begin
    Result := CustomMessage('OtherScopeAborted');
    Exit;
  end;

  UpdateStatus('Removing the other KiwiMS installation ...');

  // Removing an all-users install needs elevation, so this raises a UAC prompt
  // that /VERYSILENT cannot suppress. SW_SHOW so the user is not staring at a
  // stalled progress bar while the consent dialog waits behind the wizard.
  if not Exec(Uninstaller, '/VERYSILENT /SUPPRESSMSGBOXES /NORESTART', '',
              SW_SHOW, ewWaitUntilTerminated, ResultCode) then
  begin
    Result := CustomMessage('OtherScopeFailed');
    Exit;
  end;

  // The uninstaller hands off to a temporary copy of itself and returns before
  // the registry entry is gone, so poll rather than trusting the exit code.
  Waited := 0;
  while (Waited < 600) and (GetOtherScopeUninstaller(Location, OtherIsAllUsers) <> '') do
  begin
    Sleep(500);
    Waited := Waited + 1;
  end;

  if GetOtherScopeUninstaller(Location, OtherIsAllUsers) <> '' then
    Result := CustomMessage('OtherScopeFailed');
end;

function PrepareToInstall(var NeedsRestart: Boolean): String;
var
  Uninstaller, LegacyDir: string;
  ResultCode, Waited: Integer;
begin
  // Clear a rival install in the other scope before touching anything else.
  Result := RemoveOtherScopeInstall();
  if Result <> '' then Exit;

  Uninstaller := GetLegacyUninstaller();
  if (Uninstaller = '') or (not FileExists(Uninstaller)) then Exit;

  UpdateStatus('Removing the previous KiwiMS installation ...');
  if not Exec(Uninstaller, '/VERYSILENT /SUPPRESSMSGBOXES /NORESTART', '',
              SW_HIDE, ewWaitUntilTerminated, ResultCode) then Exit;

  Waited := 0;
  while (Waited < 600) and RegKeyExists(HKCU, UninstallSubKey) do
  begin
    Sleep(500);
    Waited := Waited + 1;
  end;

  LegacyDir := ExpandConstant('{localappdata}\KiwiMS');
  DelTree(LegacyDir + '\env_kiwims', True, True, True);
  DelTree(LegacyDir + '\R-Portable', True, True, True);
  DelTree(LegacyDir + '\renv', True, True, True);
  DelTree(LegacyDir + '\app', True, True, True);
  DelTree(LegacyDir + '\resources', True, True, True);
end;

procedure InitializeWizard;
begin
  InstallationFailed := False;
  // No custom scope page to create any more - Inno's own privileges-override
  // page (enabled by the "dialog" flag above) handles the all-users/current-
  // user choice, including self-relaunching Setup elevated when needed. It is
  // inserted automatically right after Welcome, in the same slot the old
  // custom page used, so DefaultDirName (GetDefaultDir) still resolves
  // correctly on the Select Destination page that follows it.
end;

procedure CurStepChanged(CurStep: TSetupStep);
var
  ResultCode: Integer;
  LogFile, PsArgs, UnpackCmd, CompileCmd: string;
begin
  LogFile := ExpandConstant('{#KiwiMSLogFile}');

  if CurStep = ssPostInstall then
  begin
    AdoptInstallOf32BitMode();

    // Step 1: Run config.ps1 — initialises the log file and user data directory
    UpdateStatus('Configuring KiwiMS...');
    UpdateProgress(80);
    PsArgs := '-NonInteractive -ExecutionPolicy Bypass -File "' + ExpandConstant('{tmp}\config.ps1') + '"'
            + ' -basePath "' + ExpandConstant('{app}') + '"'
            + ' -userDataPath "' + ExpandConstant('{localappdata}\KiwiMS') + '"'
            + ' -envName "kiwims"'
            + ' -logFile "' + LogFile + '"'
            + ' -installScope "' + GetInstallScope('') + '"';
    // Reported, but the installation goes on: what the script sets up, the
    // launcher makes for itself on the first start if it can, and PowerShell
    // may have refused the script itself (a Group Policy execution policy).
    if not Exec('powershell.exe', PsArgs, '', SW_HIDE, ewWaitUntilTerminated, ResultCode)
       or (ResultCode <> 0) then
    begin
      ForceDirectories(ExtractFileDir(LogFile));
      SaveStringToFile(LogFile,
        '[ERROR] config.ps1 failed with exit code: ' + IntToStr(ResultCode) + #13#10, True);
      SuppressibleMsgBox(FmtMessage(CustomMessage('ConfigFailed'), [IntToStr(ResultCode), LogFile]),
        mbError, MB_OK, IDOK);
    end;

    // Step 1.5: Install VC++ 2015-2022 Redistributable — required by Python and
    // conda-unpack.exe (VCRUNTIME140.dll). Exit code 1638 means already installed.
    UpdateStatus('Installing Visual C++ runtime...');
    UpdateProgress(82);
    Exec(ExpandConstant('{tmp}\VC_redist.x64.exe'),
         '/quiet /norestart', '', SW_HIDE, ewWaitUntilTerminated, ResultCode);
    if ResultCode = 1638 then
      SaveStringToFile(LogFile,
        '[INFO] VC++ redistributable exit code: 1638 (a same or newer version is already installed).' + #13#10, True)
    else
      SaveStringToFile(LogFile,
        '[INFO] VC++ redistributable exit code: ' + IntToStr(ResultCode) + #13#10, True);

    // Step 2: Run conda-unpack.exe via PowerShell so output is captured in the log
    UpdateStatus('Finalizing portable environment ...');
    UpdateProgress(90);
    UnpackCmd := '& ' + PsQuote(ExpandConstant('{app}\env_kiwims\Scripts\conda-unpack.exe'))
               + ' *>&1 | Add-Content -LiteralPath ' + PsQuote(LogFile)
               + '; exit $LASTEXITCODE';
    PsArgs := '-NonInteractive -ExecutionPolicy Bypass -Command ' + Chr(34) + UnpackCmd + Chr(34);

    if not Exec('powershell.exe', PsArgs, ExpandConstant('{app}'), SW_HIDE, ewWaitUntilTerminated, ResultCode)
       or (ResultCode <> 0) then
    begin
      SaveStringToFile(LogFile,
        '[ERROR] conda-unpack.exe failed with exit code: ' + IntToStr(ResultCode) + #13#10, True);
      MsgBox('Failed to finalize the environment. Please check write permissions.', mbError, MB_OK);
      InstallationFailed := True;
    end else
    begin
      SaveStringToFile(LogFile, '[OK] conda-unpack.exe completed successfully.' + #13#10, True);
    end;

    // Step 2.5: Pre-compile the Python environment to bytecode.
    //
    // Python validates a cached .pyc against the mtime of its .py, and that check
    // does not survive being installed. The installer writes destination timestamps
    // at a coarser resolution than the source tree carries, so roughly 4,500 of the
    // ~9,800 shipped .pyc files land one second off their source and are discarded
    // on first import; a further ~3,700 are already stale in the packed environment,
    // where conda stamped the .py files with the env-creation date while the .pyc
    // came from the upstream package build. About 90% of the environment therefore
    // recompiles from source, in every process that imports it. Measured on the
    // UniDec import chain (1,589 modules): 6.2 s recompiling versus 1.8 s cached,
    // paid by every worker in the pool, concurrently, on every run.
    //
    // --invalidation-mode unchecked-hash writes bytecode stamped with the source
    // hash rather than its mtime, and never revalidated. That makes it immune to
    // however a copy treats timestamps, and it matters most for an all-users
    // install: %ProgramFiles% is read-only for a normal user, so Python cannot
    // silently repair the cache on first run the way it can under %LOCALAPPDATA%,
    // and without this the full compile cost is paid on every run forever.
    //
    // Ordering is load-bearing. This must run AFTER conda-unpack: hash-based
    // bytecode is never rechecked, so a source file conda-unpack rewrites has to be
    // compiled afterwards or the rewritten prefix is silently ignored. Stale
    // bytecode cannot survive an upgrade either, because [InstallDelete] clears
    // env_kiwims before the new payload is written.
    //
    // -W ignore drops some sixty upstream SyntaxWarnings for invalid escape
    // sequences in UniDec, multiplierz and pyteomics; the modules they come from
    // compile correctly, and the warnings would otherwise fill the install log.
    // -x skips the three files no Python 3 can compile - contrib\netpubsub.py,
    // contrib\wx_monitor.py (both Python 2 relics inside pubsub) and
    // multiplierz\mzTools\chargeTransform.py - none of which is reachable from
    // `import unidec` or could ever be imported. With those excluded a clean run
    // exits 0, so a non-zero code in the log is a real signal rather than noise.
    // Either way the install continues: worst case the environment starts slower.
    //
    // Two passes, because the parallel workers are Python processes themselves.
    // Each one imports part of the standard library (concurrent.futures.process,
    // _compression, ...) and, through the .pth files, a few site-packages modules.
    // Compiling those same files in parallel meant one worker replacing a .pyc
    // another had open, which Windows refuses ("[WinError 5] Access denied" on a
    // reinstall). So the standard library (~730 files, ~8 s) is compiled first,
    // in one process, and only then site-packages in parallel. -S keeps site and
    // the .pth files out of the workers, so all they load is standard library
    // bytecode that is already final.
    UpdateStatus('Pre-compiling the Python environment ...');
    UpdateProgress(94);
    CompileCmd := '& ' + PsQuote(ExpandConstant('{app}\env_kiwims\python.exe'))
                + ' -W ignore -m compileall -q -f --invalidation-mode unchecked-hash'
                + ' -x ' + PsQuote('\\site-packages\\')
                + ' ' + PsQuote(ExpandConstant('{app}\env_kiwims\Lib'))
                + ' *>&1 | Add-Content -LiteralPath ' + PsQuote(LogFile)
                + '; $stdlibExit = $LASTEXITCODE; '
                + '& ' + PsQuote(ExpandConstant('{app}\env_kiwims\python.exe'))
                + ' -S -W ignore -m compileall -q -f -j 0 --invalidation-mode unchecked-hash'
                + ' -x ' + PsQuote('(netpubsub|wx_monitor|chargeTransform)\.py$')
                + ' ' + PsQuote(ExpandConstant('{app}\env_kiwims\Lib\site-packages'))
                + ' *>&1 | Add-Content -LiteralPath ' + PsQuote(LogFile)
                + '; exit [math]::Max($stdlibExit, $LASTEXITCODE)';
    PsArgs := '-NonInteractive -ExecutionPolicy Bypass -Command ' + Chr(34) + CompileCmd + Chr(34);

    if not Exec('powershell.exe', PsArgs, ExpandConstant('{app}'), SW_HIDE, ewWaitUntilTerminated, ResultCode) then
      SaveStringToFile(LogFile,
        '[WARN] compileall could not be started; the first deconvolution will be slow.' + #13#10, True)
    else if ResultCode = 0 then
      SaveStringToFile(LogFile,
        '[OK] compileall regenerated the environment bytecode.' + #13#10, True)
    else
      SaveStringToFile(LogFile,
        '[WARN] compileall exited ' + IntToStr(ResultCode) +
        '; a module failed to compile and will be recompiled on every run.' + #13#10, True);

    // Remove conda-meta/ so reticulate does not detect env_kiwims as a conda environment
    UpdateStatus('Cleaning up environment metadata ...');
    DelTree(ExpandConstant('{app}\env_kiwims\conda-meta'), True, True, True);
    SaveStringToFile(LogFile, '[OK] conda-meta removed.' + #13#10, True);

    // Step 3: Warm up the first start (see setup\warmup.ps1). Windows Defender
    // scans every R and Python binary the first time it is loaded, which made
    // the first launch after an install take ~80 s instead of ~10 s and the
    // first deconvolution sit on "Initializing" for ~170 s instead of ~16 s.
    // Loading the same files once here moves that wait into the progress bar.
    //
    // As the original user, because the matplotlib and multiplierz caches it
    // creates are per-user. After compileall, so it loads the final bytecode,
    // and after the conda-meta cleanup, so reticulate sees what a real start
    // sees. Never fatal; the script logs and always exits 0.
    if not InstallationFailed then
    begin
      UpdateStatus('Preparing KiwiMS for its first start (this can take a few minutes) ...');
      UpdateProgress(97);
      PsArgs := '-NonInteractive -ExecutionPolicy Bypass -File "' + ExpandConstant('{app}\warmup.ps1') + '"'
              + ' -basePath "' + ExpandConstant('{app}') + '"'
              + ' -logFile "' + LogFile + '"';
      // ResultCode is only logged: the script exits 0 on every path it controls,
      // so a non-zero code means PowerShell itself refused it (e.g. a Group
      // Policy execution policy overriding -ExecutionPolicy Bypass).
      if not ExecAsOriginalUser('powershell.exe', PsArgs, ExpandConstant('{app}'), SW_HIDE,
                                ewWaitUntilTerminated, ResultCode) then
        SaveStringToFile(LogFile,
          '[WARN] First-start warm-up could not be started; the first start will be slow.' + #13#10, True)
      else if ResultCode <> 0 then
        SaveStringToFile(LogFile,
          '[WARN] First-start warm-up exited ' + IntToStr(ResultCode) + '; the first start may be slow.' + #13#10, True);
    end;

    UpdateProgress(100);
    if InstallationFailed then Abort;
  end;
end;

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
var
  UserDataDir, SettingsDir: string;
begin
  if CurUninstallStep <> usPostUninstall then Exit;

  // Known limit: an all-users uninstall runs elevated, so {localappdata} here
  // (and in [UninstallDelete]) is the elevating account's profile. If that is
  // not the person who ran KiwiMS, their own profile keeps its logs and the
  // prompt below never appears. The uninstaller has no ExecAsOriginalUser
  // counterpart to fix this with; it is left as it always was.

  // Log directory used by releases before logs moved under {localappdata}.
  // Program state like the rest of the logs, so it goes without asking.
  DelTree(ExpandConstant('{userdocs}\KiwiMS\logs'), True, True, True);

  UserDataDir := ExpandConstant('{localappdata}\KiwiMS');
  SettingsDir := UserDataDir + '\settings';

  // [UninstallDelete] has already taken the program state by now, so what can
  // still be here is the user's own settings (user_settings.R). Those are
  // removed only when asked for: keeping them is what lets a reinstall come
  // back with the user's configuration. Reports and result files under
  // Documents are never touched.
  // Answering Yes clears the whole profile folder, as it always did: besides
  // the settings it also takes anything an older layout left at the top level
  // (a pre-2.x install lived here, and PrepareToInstall only clears its
  // subfolders), which would otherwise keep the folder alive for good.
  if DirExists(SettingsDir) then
  begin
    if SuppressibleMsgBox(CustomMessage('RemoveUserData'), mbConfirmation,
                          MB_YESNO or MB_DEFBUTTON2, IDNO) = IDYES then
      DelTree(UserDataDir, True, True, True);
  end;

  // [UninstallDelete] runs before the installed files are deleted, so the
  // folders that only just became empty are removed here instead. With both
  // delete flags False, DelTree removes a directory only if it is empty, so
  // anything the user put there keeps its folder. Children before parents.
  //
  // The Documents folders are legacy: installs up to 0.8.x put the report
  // files there, while the app now ships them under {app}\app\report. They
  // are still swept so upgrading from such a version and uninstalling does
  // not leave the empty tree behind. Reports and result files the user saved
  // there keep their folder - that is the point of the empty-only flags.
  DelTree(UserDataDir, True, False, False);
  // Inno removes the install and Start Menu folders only if it created them,
  // which after an upgrade over a 32-bit-mode install the previous one did
  DelTree(ExpandConstant('{app}'), True, False, False);
  DelTree(ExpandConstant('{autoprograms}\KiwiMS'), True, False, False);
  DelTree(ExpandConstant('{userdocs}\KiwiMS\report'), True, False, False);
  DelTree(ExpandConstant('{userdocs}\KiwiMS'), True, False, False);
  DelTree(ExpandConstant('{commondocs}\KiwiMS\report'), True, False, False);
  DelTree(ExpandConstant('{commondocs}\KiwiMS'), True, False, False);
end;