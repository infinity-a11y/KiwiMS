<#
    Builds KiwiMS-Windows-x86_64.exe end to end.

        1. dev\build-launcher.ps1   compile KiwiMS.exe (csc.exe, built into Windows)
        2. compileall               refresh env_kiwims bytecode
        3. ISCC setup_script.iss

    Prerequisites, none of which this script creates:
        - KiwiMS_App\env_kiwims\   conda-pack output of the kiwims environment
        - KiwiMS_App\renv\library\ restored R library
        - KiwiMS_App\R-Portable\   portable R 4.5.2
        - Inno Setup 6 (ISCC.exe)

    Usage:
        .\dev\build-installer.ps1          unsigned development build
        .\dev\build-installer.ps1 -Sign    signed release build

    Signing (-Sign) uses Azure Artifact Signing. ISCC signs KiwiMS.exe,
    KiwiMS.FolderDialog.exe, the uninstaller and the installer; the bundled R and
    Python files are third-party code and stay as their publishers shipped them.
    The account is named in setup\signing.json, which holds no secrets: access comes
    from the Azure CLI login, whose identity needs the role "Artifact Signing
    Certificate Profile Signer". One-time setup of the signing machine:
        winget install -e --id Microsoft.AzureCLI
        winget install -e --id Microsoft.Azure.ArtifactSigningClientTools
        Windows SDK signing tools, 10.0.22621 or later (signtool.exe)
        az login
    The certificates live three days, so a signature is only worth anything with its
    timestamp; the build fails if one is missing.
#>

[CmdletBinding()]
param(
    # Explicit path to ISCC.exe if it is not in PATH or the default location.
    [string] $Iscc,
    # Sign the build. Off by default so that anyone can build without Azure access.
    [switch] $Sign,
    # Explicit paths to the x64 signtool.exe and Azure.CodeSigning.Dlib.dll if they
    # are not in their default locations.
    [string] $SignTool,
    [string] $Dlib = "$env:LOCALAPPDATA\Microsoft\MicrosoftArtifactSigningClientTools\Azure.CodeSigning.Dlib.dll"
)

$ErrorActionPreference = 'Stop'

$appRoot = Split-Path -Parent $PSScriptRoot   # ...\KiwiMS_App
$repoRoot = Split-Path -Parent $appRoot        # ...\KiwiMS
$issFile = Join-Path $repoRoot 'setup_script.iss'

Write-Host ""
Write-Host "=============================================" -ForegroundColor Cyan
Write-Host "       Building KiwiMS installer" -ForegroundColor Cyan
Write-Host "=============================================" -ForegroundColor Cyan
Write-Host "  Repo root : $repoRoot"
Write-Host ""

# --- Prerequisites --------------------------------------------------------------
# conda-unpack, unidec and requests stand for a complete env_kiwims: without
# conda-unpack the install aborts on the user's machine, unidec is missing when the
# pip half of the environment failed to install, and requests when pip took it from
# the builder's own user site-packages (see resources\environment.lock.yml).
foreach ($required in @(
        (Join-Path $appRoot 'env_kiwims\Scripts\conda-unpack.exe'),
        (Join-Path $appRoot 'env_kiwims\Scripts\conda-unpack-script.py'),
        (Join-Path $appRoot 'env_kiwims\Lib\site-packages\unidec'),
        (Join-Path $appRoot 'env_kiwims\Lib\site-packages\requests'),
        (Join-Path $appRoot 'renv\library'),
        (Join-Path $appRoot 'R-Portable'),
        $issFile
    )) {
    if (-not (Test-Path $required)) {
        Write-Host "[ERROR] Missing prerequisite: $required" -ForegroundColor Red
        exit 1
    }
}

# R's own file list shows whether R-Portable was copied completely. A partial copy
# builds without complaint, but R then cannot start on the user's machine.
$rRoot = Join-Path $appRoot 'R-Portable'
$missingR = @([System.IO.File]::ReadAllLines((Join-Path $rRoot 'MD5')) |
        ForEach-Object { $_.Substring(34) } |
        Where-Object { -not [System.IO.File]::Exists("$rRoot\$_") })
if ($missingR.Count -gt 0) {
    Write-Host "[ERROR] R-Portable is incomplete: $($missingR.Count) files are missing, e.g. $($missingR[0])" -ForegroundColor Red
    Write-Host "        Copy it again from a complete R installation of the same version." -ForegroundColor Red
    exit 1
}

# --- VC++ redistributable ------------------------------------------------------
# setup_script.iss bundles setup\VC_redist.x64.exe into the installer and runs it
# during post-install - the portable Python and conda-unpack.exe need
# VCRUNTIME140.dll. It is a ~24 MB Microsoft binary and is deliberately not
# committed (.gitignore); this step fetches it so the installer stays
# self-contained for offline end-user installs. To build without network access,
# place the file at setup\VC_redist.x64.exe by hand beforehand.
#
# The aka.ms link always serves the current 14.4x redistributable. Note that
# 14.40+ requires Windows 10 or later; if support for an older OS floor is ever
# needed, pin this URL to a specific redist version instead of "release".
$vcRedist = Join-Path $repoRoot 'setup\VC_redist.x64.exe'
if (-not (Test-Path $vcRedist)) {
    Write-Host "[0/4] Downloading VC++ 2015-2022 redistributable" -ForegroundColor Cyan
    $vcUrl = 'https://aka.ms/vs/17/release/vc_redist.x64.exe'
    $vcTmp = "$vcRedist.download"
    try {
        # Windows PowerShell 5.1 does not reliably negotiate TLS 1.2, which the
        # Microsoft CDN requires.
        [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
        $previousProgress = $ProgressPreference
        $ProgressPreference = 'SilentlyContinue'   # ~10x faster for a 24 MB file in PS 5.1
        Invoke-WebRequest -Uri $vcUrl -OutFile $vcTmp -UseBasicParsing
        $ProgressPreference = $previousProgress

        # Guard against a truncated or tampered download without pinning a hash
        # (the URL intentionally tracks the latest release).
        $sig = Get-AuthenticodeSignature -LiteralPath $vcTmp
        if ($sig.Status -ne 'Valid' -or $sig.SignerCertificate.Subject -notmatch 'Microsoft Corporation') {
            throw "Authenticode check failed (status: $($sig.Status); signer: $($sig.SignerCertificate.Subject))"
        }
        Move-Item -Force -LiteralPath $vcTmp -Destination $vcRedist
        $vcVer = (Get-Item $vcRedist).VersionInfo.ProductVersion
        Write-Host ("      vc_redist.x64.exe $vcVer ({0:N1} MB)" -f ((Get-Item $vcRedist).Length / 1MB)) -ForegroundColor Green
    }
    catch {
        if (Test-Path $vcTmp) { Remove-Item -Force -LiteralPath $vcTmp }
        Write-Host "[ERROR] Could not obtain vc_redist.x64.exe: $_" -ForegroundColor Red
        Write-Host "        Download it from $vcUrl" -ForegroundColor Red
        Write-Host "        and place it at $vcRedist" -ForegroundColor Red
        exit 1
    }
}

if (-not $Iscc) {
    $candidates = @(
        'ISCC.exe',
        "${env:ProgramFiles(x86)}\Inno Setup 6\ISCC.exe",
        "$env:ProgramFiles\Inno Setup 6\ISCC.exe",
        # Per-user install (winget install JRSoftware.InnoSetup without admin)
        "$env:LOCALAPPDATA\Programs\Inno Setup 6\ISCC.exe"
    )
    foreach ($candidate in $candidates) {
        $found = Get-Command $candidate -ErrorAction SilentlyContinue
        if ($found) { $Iscc = $found.Source; break }
    }
}
if (-not $Iscc) {
    Write-Host "[ERROR] ISCC.exe not found. Install Inno Setup 6 or pass -Iscc <path>." -ForegroundColor Red
    exit 1
}

# --- Signing prerequisites -------------------------------------------------------
# Checked up front, with a test signature, so a missing tool, an expired login or a
# blocked library does not surface only during the build.
$isccArgs = @()
if ($Sign) {
    if (-not $SignTool) {
        # Older versions cannot load the signing library
        $SignTool = Get-ChildItem "${env:ProgramFiles(x86)}\Windows Kits\10\bin\10.*\x64\signtool.exe" -ErrorAction SilentlyContinue |
            Where-Object { [version]$_.Directory.Parent.Name -ge [version]'10.0.22621.0' } |
            Sort-Object { [version]$_.Directory.Parent.Name } |
            Select-Object -Last 1 -ExpandProperty FullName
    }
    $signMetadata = Join-Path $repoRoot 'setup\signing.json'
    $problem = $null
    if (-not $SignTool -or -not (Test-Path $SignTool)) {
        $problem = 'signtool.exe 10.0.22621 or later not found. Install the Windows SDK signing tools or pass -SignTool <path>.'
    }
    elseif (-not (Test-Path $Dlib)) {
        $problem = "Azure.CodeSigning.Dlib.dll not found at $Dlib. Install the Artifact Signing Client Tools or pass -Dlib <path>."
    }
    elseif (-not (Test-Path $signMetadata)) {
        $problem = "Missing $signMetadata"
    }
    elseif (-not (Get-Command az -ErrorAction SilentlyContinue)) {
        $problem = 'Azure CLI (az) not found.'
    }
    else {
        & az account get-access-token --resource https://codesigning.azure.net --output none
        if ($LASTEXITCODE -ne 0) { $problem = 'No Azure access token for signing. Run: az login' }
    }
    if (-not $problem) {
        # One real signature on a small file shows whether the library, the account
        # and the role work, before the long part of the build
        Write-Host "Signing a test file" -ForegroundColor Cyan
        $probe = Join-Path ([IO.Path]::GetTempPath()) "kiwims-sign-test-$PID.exe"
        Copy-Item "$env:WINDIR\System32\where.exe" $probe -Force
        $previousEap = $ErrorActionPreference
        $ErrorActionPreference = 'Continue'   # stderr of signtool is output, not an error
        $signOutput = & $SignTool sign /v /fd SHA256 /tr http://timestamp.acs.microsoft.com /td SHA256 /dlib $Dlib /dmdf $signMetadata $probe 2>&1 |
            ForEach-Object { "$_" }
        $signExit = $LASTEXITCODE
        $ErrorActionPreference = $previousEap
        Remove-Item $probe -Force -ErrorAction SilentlyContinue
        if ($signExit -ne 0) {
            $signOutput | Write-Host
            $problem = "The test signature failed (signtool exit code $signExit), see its output above."
            # Without .NET, signtool ends with 3 and prints nothing
            if ($signExit -eq 3) { $problem += ' Is the x64 .NET 8 runtime installed?' }
            if ("$signOutput" -match 'No certificates were found') {
                # signtool says so when it could not load the library, without the
                # reason. Loading it here gives the reason.
                Add-Type -Namespace KiwiMS -Name Native -MemberDefinition '[DllImport("kernel32", SetLastError = true, CharSet = CharSet.Unicode)] public static extern System.IntPtr LoadLibraryEx(string file, System.IntPtr reserved, uint flags);'
                $handle = [KiwiMS.Native]::LoadLibraryEx($Dlib, [IntPtr]::Zero, 8)
                $code = [Runtime.InteropServices.Marshal]::GetLastWin32Error()
                $problem = 'signtool did not use the Azure signing library and looked for a local certificate.'
                if ($handle -eq [IntPtr]::Zero) {
                    $problem += " Windows cannot load $Dlib (error ${code}: $((New-Object ComponentModel.Win32Exception $code).Message))."
                }
            }
        }
    }
    if ($problem) {
        Write-Host "[ERROR] $problem" -ForegroundColor Red
        exit 1
    }
    # $q and $f are Inno's placeholders for a quote and the quoted file to sign
    $isccArgs = @(
        '/DSign'
        ('/Skiwims=$q{0}$q sign /v /fd SHA256 /tr http://timestamp.acs.microsoft.com /td SHA256 /dlib $q{1}$q /dmdf $q{2}$q $f' -f $SignTool, $Dlib, $signMetadata)
    )
}

# --- Sanity check: the environment must still be intact --------------------------
# conda-unpack rewrites the build prefix in every file conda-pack recorded, and a
# missing entry aborts the install rather than being skipped. Catch that here, at build
# time, instead of on a user's machine.
$unpackScript = Join-Path $appRoot 'env_kiwims\Scripts\conda-unpack-script.py'
Write-Host "[1/4] Checking conda-unpack manifest" -ForegroundColor Cyan
$entryPattern = [regex]"^\('([^']+)',\s*'"
$envRoot = Join-Path $appRoot 'env_kiwims'
$total = 0
$missing = @()
foreach ($line in [System.IO.File]::ReadAllLines($unpackScript)) {
    $m = $entryPattern.Match($line)
    if (-not $m.Success) { continue }
    $total++
    $rel = ($m.Groups[1].Value -replace '\\\\', '/') -replace '\\', '/'
    $full = Join-Path $envRoot ($rel -replace '/', '\')
    if (-not (Test-Path -LiteralPath $full)) { $missing += $full }
}
if ($missing.Count -gt 0) {
    Write-Host ("[ERROR] {0:N0} of {1:N0} manifest entries are missing from env_kiwims." -f $missing.Count, $total) -ForegroundColor Red
    Write-Host "        conda-unpack would fail and the install would abort. Rebuild the" -ForegroundColor Red
    Write-Host "        environment from resources\environment.yml and re-run conda-pack." -ForegroundColor Red
    Write-Host "        First few missing:" -ForegroundColor Red
    $missing | Select-Object -First 5 | ForEach-Object { Write-Host ("          " + $_) -ForegroundColor DarkGray }
    exit 1
}
Write-Host ("      {0:N0} manifest entries, all present." -f $total) -ForegroundColor Green

# --- Version ---------------------------------------------------------------------
# KiwiMS.exe and the .iss both read resources\version.txt themselves, so they cannot
# drift. README.md and CITATION carry literal copies and can, so warn about it here
# rather than discovering it after the release is tagged. Not fatal: the mismatch
# never reaches the installer.
& (Join-Path $PSScriptRoot 'set-version.ps1') -Check
if ($LASTEXITCODE -ne 0) {
    Write-Host "[WARN] Continuing with the build - fix the documents before tagging." -ForegroundColor Yellow
}
Write-Host ""

# --- Launcher --------------------------------------------------------------------
Write-Host "[2/4] Compiling KiwiMS.exe" -ForegroundColor Cyan
$global:LASTEXITCODE = 0
& (Join-Path $appRoot 'dev\build-launcher.ps1') -NoPause
if ($LASTEXITCODE -ne 0) {
    Write-Host "[ERROR] Launcher compilation failed." -ForegroundColor Red
    exit 1
}

# --- Python bytecode -------------------------------------------------------------
# Ship bytecode that does not depend on file timestamps. Python validates a .pyc
# against the mtime of its .py, and nothing in this pipeline preserves those
# exactly: roughly 3,700 of the ~9,800 .pyc files in env_kiwims are already stale
# here, because conda stamped the .py files with the env-creation date while the
# .pyc came from the upstream package build, and the installer's coarser
# timestamps invalidate a further ~4,500 on the way in. The environment then
# recompiles about 90% of itself in every process that imports it - 6.2 s against
# 1.8 s for the UniDec import chain, paid by every worker on every run.
#
# --invalidation-mode unchecked-hash stamps each .pyc with the hash of its source
# rather than its mtime and never revalidates it, so the cache survives any copy.
# setup_script.iss runs this again after conda-unpack, which is the authoritative
# pass (conda-unpack rewrites prefixes inside some sources, and hash-based
# bytecode is never rechecked). Doing it here as well means the shipped payload is
# already correct should that step ever be skipped or fail.
Write-Host ""
Write-Host "[3/4] Pre-compiling the Python environment" -ForegroundColor Cyan
$envPython = Join-Path $appRoot 'env_kiwims\python.exe'
$envLib = Join-Path $appRoot 'env_kiwims\Lib'
if (Test-Path $envPython) {
    # -W ignore silences some sixty upstream SyntaxWarnings for invalid escape
    # sequences ("C:\Data\..." paths, unescaped regexes) in UniDec, multiplierz and
    # pyteomics. They are noise from third-party source, and the modules they come
    # from compile correctly. That they appear at this step at all is the point of
    # it: they used to be emitted at run time, in every worker, because those
    # modules were being recompiled on every single import.
    #
    # -x skips the three files no Python 3 can compile: contrib\netpubsub.py holds
    # pseudo-code and contrib\wx_monitor.py uses the Python 2 "raise Error, msg"
    # form (both are relics shipped inside pubsub), and
    # multiplierz\mzTools\chargeTransform.py declares a global after using it. None
    # of them is reachable from `import unidec` and none could ever be imported, so
    # excluding them costs nothing and makes a non-zero exit code meaningful again.
    #
    # Positron and VS Code terminals set PYTHONPYCACHEPREFIX, which sends every .pyc
    # to the editor's own cache instead of env_kiwims: the payload is left as it was,
    # and the mirrored paths can exceed MAX_PATH. Clear it for this call.
    #
    # Two passes, as in setup_script.iss: the parallel workers import standard
    # library modules themselves, and Windows refuses to replace a .pyc another
    # worker has open (WinError 5). So the standard library goes first, in one
    # process, then site-packages in parallel, with -S keeping the .pth files out.
    $previousPrefix = $env:PYTHONPYCACHEPREFIX
    $env:PYTHONPYCACHEPREFIX = $null
    $previousEap = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    & $envPython -W ignore -m compileall -q -f `
        --invalidation-mode unchecked-hash `
        -x '\\site-packages\\' $envLib
    $stdlibExit = $LASTEXITCODE
    & $envPython -S -W ignore -m compileall -q -f -j 0 `
        --invalidation-mode unchecked-hash `
        -x '(netpubsub|wx_monitor|chargeTransform)\.py$' (Join-Path $envLib 'site-packages')
    $compileExit = [math]::Max($stdlibExit, $LASTEXITCODE)
    $ErrorActionPreference = $previousEap
    $env:PYTHONPYCACHEPREFIX = $previousPrefix
    $global:LASTEXITCODE = 0
    if ($compileExit -eq 0) {
        Write-Host "      Bytecode regenerated for the whole environment." -ForegroundColor Green
    }
    else {
        Write-Host "[WARN] compileall exited $compileExit - a module failed to compile." -ForegroundColor Yellow
        Write-Host "       Not fatal, but worth reading: the environment starts slower" -ForegroundColor Yellow
        Write-Host "       for whatever no longer has cached bytecode." -ForegroundColor Yellow
    }
}
else {
    Write-Host "[WARN] $envPython not found - skipping pre-compilation." -ForegroundColor Yellow
}

# --- Installer -------------------------------------------------------------------
Write-Host ""
Write-Host "[4/4] Compiling the installer (this takes a while)" -ForegroundColor Cyan
& $Iscc @isccArgs $issFile
if ($LASTEXITCODE -ne 0) {
    Write-Host "[ERROR] ISCC failed." -ForegroundColor Red
    exit 1
}

$output = Join-Path $repoRoot 'KiwiMS-Windows-x86_64.exe'

if ($Sign) {
    # /tw turns a missing timestamp into a non-zero exit code
    foreach ($file in (Join-Path $appRoot 'KiwiMS.exe'), (Join-Path $appRoot 'KiwiMS.FolderDialog.exe'), $output) {
        & $SignTool verify /pa /tw /v $file
        if ($LASTEXITCODE -ne 0) {
            Write-Host "[ERROR] Signature check failed, do not release this build: $file" -ForegroundColor Red
            exit 1
        }
    }
}
Write-Host ""
Write-Host "=============================================" -ForegroundColor Green
Write-Host "  Installer built ($(if ($Sign) { 'signed' } else { 'UNSIGNED - use -Sign for a release' }))" -ForegroundColor Green
if (Test-Path $output) {
    Write-Host ("  {0} ({1:N0} MB)" -f $output, ((Get-Item $output).Length / 1MB)) -ForegroundColor Green
}
Write-Host "=============================================" -ForegroundColor Green
