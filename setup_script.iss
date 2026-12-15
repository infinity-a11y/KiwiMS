#define KiwiMSLogFile "{localappdata}\KiwiMS\kiwims_setup.log"

; Package folders of the renv library that are not shipped (see [Files])
#define DevOnlyPackages "x86_64-w64-mingw32\BH,x86_64-w64-mingw32\cpp11,x86_64-w64-mingw32\Rhdf5lib,x86_64-w64-mingw32\testthat"

; The renv library of R-Portable's R version, the only one shipped: an R of another
; version opening the project (an IDE, say) adds its own folder next to it
#define RLibrary "R-4.5"
#if !DirExists(AddBackslash(SourcePath) + "KiwiMS_App\renv\library\windows\" + RLibrary)
  #error The renv library named by RLibrary was not found: set it to R-Portable's R version
#endif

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

[Setup]
AppName=KiwiMS
AppId=KiwiMS
AppVersion={#AppVer}
AppPublisher=Marian Freisleben
DefaultDirName={autopf}\KiwiMS
DefaultGroupName=KiwiMS
Compression=lzma2
SolidCompression=yes
OutputDir=.
OutputBaseFilename=KiwiMS-Windows-x86_64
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
CloseApplications=no
RestartApplications=no

[Languages]
Name: "en"; MessagesFile: "compiler:Default.isl"
Name: "de"; MessagesFile: "compiler:Languages\German.isl"

[Files]
Source: "KiwiMS_App\KiwiMS.exe"; DestDir: "{app}";
Source: "KiwiMS_App\.Renviron"; DestDir: "{app}";
Source: "KiwiMS_App\.Rprofile"; DestDir: "{app}";
Source: "KiwiMS_App\.renvignore"; DestDir: "{app}";
Source: "KiwiMS_App\app.R"; DestDir: "{app}";
Source: "KiwiMS_App\renv.lock"; DestDir: "{app}";
; Packages needed only to build packages (headers: BH, cpp11, Rhdf5lib) or to
; develop KiwiMS (tests, linting, coverage) stay out of the install. renv's
; activate script still finds every package the app loads.
Source: "KiwiMS_App\renv\*"; DestDir: "{app}\renv"; Excludes: "\library"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "KiwiMS_App\renv\library\windows\{#RLibrary}\*"; DestDir: "{app}\renv\library\windows\{#RLibrary}"; Excludes: "{#DevOnlyPackages}"; Flags: ignoreversion recursesubdirs createallsubdirs
; R-Portable without what KiwiMS never uses: the manuals, R's own tests, Tcl/Tk
; and its tcltk package (no Tk windows; the folder picker is the shell dialog)
; and the message translations (the app is English). ~57 MB, ~3,500 files.
Source: "KiwiMS_App\R-Portable\*"; DestDir: "{app}\R-Portable"; Excludes: "\doc,\tests,\Tcl,\library\tcltk,\library\translations"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "KiwiMS_App\app\*"; DestDir: "{app}\app"; Flags: ignoreversion recursesubdirs createallsubdirs;
Source: "KiwiMS_App\resources\*"; DestDir: "{app}\resources"; Flags: ignoreversion recursesubdirs createallsubdirs;
Source: "setup\favicon.ico"; DestDir: "{app}"; Flags: ignoreversion
Source: "setup\config.ps1"; DestDir: "{tmp}"; Flags: deleteafterinstall
; Into {app} rather than {tmp}: it runs as the original user, who cannot read an
; elevated Setup's {tmp} when elevation used a different administrator account.
Source: "setup\warmup.ps1"; DestDir: "{app}"; Flags: deleteafterinstall
Source: "LICENSE"; DestDir: "{app}";

[InstallDelete]
Type: filesandordirs; Name: "{app}\env_kiwims"
Type: filesandordirs; Name: "{app}\renv"
Type: filesandordirs; Name: "{app}\R-Portable"
Type: filesandordirs; Name: "{app}\app"
Type: filesandordirs; Name: "{app}\resources"

[UninstallDelete]
Type: filesandordirs; Name: "{app}"
Type: files;          Name: "{localappdata}\KiwiMS\*.log"
Type: files;          Name: "{localappdata}\KiwiMS\last_cluster_log.txt"
; Written by launchers up to 1.x for the shinyFiles picker roots; nothing reads
; it since the picker became the native shell dialog. Listed so an upgrade from
; such a version does not leave a stray file that blocks the dirifempty below.
Type: files;          Name: "{localappdata}\KiwiMS\volumes.txt"
Type: dirifempty;     Name: "{localappdata}\KiwiMS"
Type: dirifempty;     Name: "{userdocs}\KiwiMS\report"
Type: dirifempty;     Name: "{userdocs}\KiwiMS"
Type: dirifempty;     Name: "{commondocs}\KiwiMS\report"
Type: dirifempty;     Name: "{commondocs}\KiwiMS"

[CustomMessages]
Description_Launch=Launch KiwiMS
RemoveUserData=Do you also want to remove your KiwiMS settings and log files?%n%nChoose No to keep them for a future installation.
de.RemoveUserData=Möchten Sie auch Ihre KiwiMS-Einstellungen und Protokolldateien entfernen?%n%nWählen Sie Nein, um sie für eine spätere Installation zu behalten.
OtherScopeAllUsers=KiwiMS is already installed for all users on this computer.%n%nKeeping both would leave you with two versions and two Start Menu entries, with no way to tell which one you are launching. Remove the existing installation now?%n%nThis needs administrator permission.
OtherScopeCurrUser=KiwiMS is already installed for the current user only.%n%nKeeping both would leave you with two versions and two Start Menu entries, with no way to tell which one you are launching. Remove the existing installation now?
OtherScopeAborted=Setup was cancelled so that the existing KiwiMS installation is left untouched. Uninstall it first, or re-run Setup and choose the same installation type it uses.
OtherScopeFailed=The existing KiwiMS installation could not be removed. Please uninstall KiwiMS from Settings > Apps, then run Setup again.
de.Description_Launch=KiwiMS starten
de.OtherScopeAllUsers=KiwiMS ist auf diesem Computer bereits für alle Benutzer installiert.%n%nBeide Installationen nebeneinander würden zwei Versionen und zwei Startmenü-Einträge bedeuten, ohne erkennen zu können, welche gestartet wird. Soll die vorhandene Installation jetzt entfernt werden?%n%nDafür sind Administratorrechte erforderlich.
de.OtherScopeCurrUser=KiwiMS ist bereits nur für den aktuellen Benutzer installiert.%n%nBeide Installationen nebeneinander würden zwei Versionen und zwei Startmenü-Einträge bedeuten, ohne erkennen zu können, welche gestartet wird. Soll die vorhandene Installation jetzt entfernt werden?
de.OtherScopeAborted=Das Setup wurde abgebrochen, damit die vorhandene KiwiMS-Installation unverändert bleibt. Deinstallieren Sie diese zuerst, oder starten Sie das Setup erneut und wählen Sie denselben Installationstyp.
de.OtherScopeFailed=Die vorhandene KiwiMS-Installation konnte nicht entfernt werden. Bitte deinstallieren Sie KiwiMS über Einstellungen > Apps und starten Sie das Setup erneut.

[Run]
Filename: "{app}\KiwiMS.exe"; Description: "{cm:Description_Launch}"; Flags: postinstall skipifsilent shellexec;

[Icons]
Name: "{group}\KiwiMS"; Filename: "{app}\KiwiMS.exe"; WorkingDir: "{app}"; IconFilename: "{app}\favicon.ico"
Name: "{userdesktop}\KiwiMS"; Filename: "{app}\KiwiMS.exe"; WorkingDir: "{app}"; IconFilename: "{app}\favicon.ico"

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
// So: check both hives unconditionally, and treat any existing entry whose
// InstallLocation differs from where THIS install is about to write as "the
// other install" - regardless of which scope either one claims to be. A
// matching InstallLocation is a same-scope, same-folder upgrade instead, and
// is left to Inno's normal in-place upgrade handling.
//
// Returns the uninstaller for the other install; OtherIsAllUsers reports which
// hive it was actually found in, for the confirmation message.
function GetOtherScopeUninstaller(var Location: string; var OtherIsAllUsers: Boolean): string;
var
  S, ThisAppDir, OtherLocation: string;
begin
  Result := '';
  Location := '';
  OtherIsAllUsers := False;
  ThisAppDir := RemoveBackslashUnlessRoot(ExpandConstant('{app}'));

  if RegQueryStringValue(HKCU, UninstallSubKey, 'UninstallString', S) then
  begin
    RegQueryStringValue(HKCU, UninstallSubKey, 'InstallLocation', OtherLocation);
    if CompareText(RemoveBackslashUnlessRoot(RemoveQuotes(Trim(OtherLocation))), ThisAppDir) <> 0 then
    begin
      Result := RemoveQuotes(Trim(S));
      Location := OtherLocation;
      OtherIsAllUsers := False;
    end;
  end;

  if Result = '' then
  begin
    // This installer is 32-bit, so a plain HKLM read is redirected through
    // WOW6432Node. Check the native view first, then the redirected one.
    if IsWin64 and RegQueryStringValue(HKLM64, UninstallSubKey, 'UninstallString', S) then
    begin
      RegQueryStringValue(HKLM64, UninstallSubKey, 'InstallLocation', OtherLocation);
      if CompareText(RemoveBackslashUnlessRoot(RemoveQuotes(Trim(OtherLocation))), ThisAppDir) <> 0 then
      begin
        Result := RemoveQuotes(Trim(S));
        Location := OtherLocation;
        OtherIsAllUsers := True;
      end;
    end
    else if RegQueryStringValue(HKLM, UninstallSubKey, 'UninstallString', S) then
    begin
      RegQueryStringValue(HKLM, UninstallSubKey, 'InstallLocation', OtherLocation);
      if CompareText(RemoveBackslashUnlessRoot(RemoveQuotes(Trim(OtherLocation))), ThisAppDir) <> 0 then
      begin
        Result := RemoveQuotes(Trim(S));
        Location := OtherLocation;
        OtherIsAllUsers := True;
      end;
    end;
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
  // custom page used, so DefaultDirName={autopf}\KiwiMS still resolves
  // correctly on the Select Destination page that follows it.
end;

procedure CurStepChanged(CurStep: TSetupStep);
var
  ResultCode: Integer;
  LogFile, PsArgs: string;
begin
  LogFile := ExpandConstant('{#KiwiMSLogFile}');

  if CurStep = ssPostInstall then
  begin
    // Step 1: Run config.ps1 — initialises the log file and user data directory
    UpdateStatus('Configuring KiwiMS...');
    UpdateProgress(80);
    PsArgs := '-NonInteractive -ExecutionPolicy Bypass -File "' + ExpandConstant('{tmp}\config.ps1') + '"'
            + ' -basePath "' + ExpandConstant('{app}') + '"'
            + ' -userDataPath "' + ExpandConstant('{localappdata}\KiwiMS') + '"'
            + ' -envName "kiwims"'
            + ' -logFile "' + LogFile + '"'
            + ' -installScope "' + GetInstallScope('') + '"';
    Exec('powershell.exe', PsArgs, '', SW_HIDE, ewWaitUntilTerminated, ResultCode);

    // Step 2: Warm up the first start (see setup\warmup.ps1). Windows Defender
    // scans every R binary and package file the first time it is loaded, which
    // made the first launch after an install take ~80 s instead of ~10 s.
    // Loading the same files once here moves that wait into the progress bar.
    // As the original user, so it sees what a real start sees. Never fatal; the
    // script logs and always exits 0.
    if not InstallationFailed then
    begin
      UpdateStatus('Preparing KiwiMS for its first start (this can take a few minutes) ...');
      UpdateProgress(90);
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
  UserDataDir: string;
begin
  if CurUninstallStep <> usPostUninstall then Exit;

  UserDataDir := ExpandConstant('{localappdata}\KiwiMS');
  if not DirExists(UserDataDir) then Exit;

  if SuppressibleMsgBox(CustomMessage('RemoveUserData'), mbConfirmation,
                        MB_YESNO or MB_DEFBUTTON2, IDNO) = IDYES then
  begin
    DelTree(UserDataDir, True, True, True);
    // Log directory used by releases before logs moved under {localappdata}.
    DelTree(ExpandConstant('{userdocs}\KiwiMS\logs'), True, True, True);
    DelTree(ExpandConstant('{userdocs}\KiwiMS'), False, False, True);
  end;
end;
