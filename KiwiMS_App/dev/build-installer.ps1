<#
    Builds KiwiMS-Windows-x86_64.exe end to end.

        1. dev\build-launcher.ps1   compile KiwiMS.exe (csc.exe, built into Windows)
        2. ISCC setup_script.iss

    Prerequisites, none of which this script creates:
        - KiwiMS_App\renv\library\ restored R library
        - KiwiMS_App\R-Portable\   portable R 4.5.2
        - KiwiMS_App\resources\converter\  the vendor-file converter with its
          licence texts: the artifact "converter" of the workflow
          .github\workflows\raw-converter.yaml, unpacked
        - Inno Setup 6 (ISCC.exe)

    Usage:
        .\dev\build-installer.ps1
#>

[CmdletBinding()]
param(
    # Explicit path to ISCC.exe if it is not in PATH or the default location.
    [string] $Iscc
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
        # The converter may only be passed on together with these texts
        (Join-Path $appRoot 'resources\converter\rawbridge.exe'),
        (Join-Path $appRoot 'resources\converter\LICENSE'),
        (Join-Path $appRoot 'resources\converter\NOTICE'),
        (Join-Path $appRoot 'resources\converter\THIRD-PARTY-LICENSES.txt'),
        $issFile
    )) {
    if (-not (Test-Path $required)) {
        Write-Host "[ERROR] Missing prerequisite: $required" -ForegroundColor Red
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
Write-Host "[1/2] Compiling KiwiMS.exe" -ForegroundColor Cyan
$global:LASTEXITCODE = 0
& (Join-Path $appRoot 'dev\build-launcher.ps1') -NoPause
if ($LASTEXITCODE -ne 0) {
    Write-Host "[ERROR] Launcher compilation failed." -ForegroundColor Red
    exit 1
}

# --- Installer -------------------------------------------------------------------
Write-Host ""
Write-Host "[2/2] Compiling the installer (this takes a while)" -ForegroundColor Cyan
& $Iscc $issFile
if ($LASTEXITCODE -ne 0) {
    Write-Host "[ERROR] ISCC failed." -ForegroundColor Red
    exit 1
}

$output = Join-Path $repoRoot 'KiwiMS-Windows-x86_64.exe'
Write-Host ""
Write-Host "=============================================" -ForegroundColor Green
Write-Host "  Installer built" -ForegroundColor Green
if (Test-Path $output) {
    Write-Host ("  {0} ({1:N0} MB)" -f $output, ((Get-Item $output).Length / 1MB)) -ForegroundColor Green
}
Write-Host "=============================================" -ForegroundColor Green
