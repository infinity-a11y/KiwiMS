<#
    Builds KiwiMS-Windows-x86_64.exe end to end.

        1. dev\get-converter.ps1    fetch the vendor-file converter, checksum verified
        2. dev\build-launcher.ps1   compile KiwiMS.exe (csc.exe, built into Windows)
        3. ISCC setup_script.iss

    Prerequisites, none of which this script creates:
        - KiwiMS_App\renv\library\ restored R library
        - KiwiMS_App\R-Portable\   portable R 4.5.2
        - Inno Setup 6 (ISCC.exe)

    Usage:
        .\dev\build-installer.ps1          unsigned development build
        .\dev\build-installer.ps1 -Sign    signed release build

    Signing (-Sign) uses Azure Artifact Signing. ISCC signs KiwiMS.exe,
    KiwiMS.FolderDialog.exe, the converter rawbridge.exe, the uninstaller and the
    installer; the bundled R files are third-party code and stay as their publishers
    shipped them. The converter is signed too because it is our own build, published
    without a signature. That happens after its checksum was verified and changes the
    file in resources\converter, so the next build fetches the original again.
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
foreach ($required in @(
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
# Checked up front, so a missing tool or an expired login does not surface only
# after the long compression step.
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

# --- Converter -------------------------------------------------------------------
Write-Host "[1/3] Fetching the vendor-file converter" -ForegroundColor Cyan
& (Join-Path $PSScriptRoot 'get-converter.ps1')
Write-Host ""

# --- Launcher --------------------------------------------------------------------
Write-Host "[2/3] Compiling KiwiMS.exe" -ForegroundColor Cyan
$global:LASTEXITCODE = 0
& (Join-Path $appRoot 'dev\build-launcher.ps1') -NoPause
if ($LASTEXITCODE -ne 0) {
    Write-Host "[ERROR] Launcher compilation failed." -ForegroundColor Red
    exit 1
}

# --- Installer -------------------------------------------------------------------
Write-Host ""
Write-Host "[3/3] Compiling the installer (this takes a while)" -ForegroundColor Cyan
& $Iscc @isccArgs $issFile
if ($LASTEXITCODE -ne 0) {
    Write-Host "[ERROR] ISCC failed." -ForegroundColor Red
    exit 1
}

$output = Join-Path $repoRoot 'KiwiMS-Windows-x86_64.exe'

if ($Sign) {
    # /tw turns a missing timestamp into a non-zero exit code
    foreach ($file in (Join-Path $appRoot 'KiwiMS.exe'), (Join-Path $appRoot 'KiwiMS.FolderDialog.exe'),
        (Join-Path $appRoot 'resources\converter\rawbridge.exe'), $output) {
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
