# =============================================
# KiwiMS Launcher Compiler
#
# Compiles dev\launcher\KiwiMS.Launcher.cs into KiwiMS.exe with the C#
# compiler of the .NET Framework that every Windows 10/11 ships (csc.exe).
# It replaced the ps2exe-compiled dev\launch.ps1: an exe that unpacks a
# PowerShell script and runs it in memory is a pattern security software
# treats as suspicious, and KiwiMS.exe is the parent of every KiwiMS process.
# The version stamped into the exe comes from resources\version.txt,
# the single source of truth for the app version.
#
# Usage:
#   Run from ANY directory - the script locates KiwiMS_App itself from its
#   own location (dev\build-launcher.ps1), so the current working directory
#   does not matter. From a PowerShell prompt:
#
#       .\build-launcher.ps1
#
#   or, from elsewhere, with a full or relative path:
#
#       C:\Projects\KiwiMS\KiwiMS_App\dev\build-launcher.ps1
#
#   Output: KiwiMS_App\KiwiMS.exe (overwritten in place).
#
#   Prerequisite: none beyond Windows (.NET Framework 4.x, built in).
#
#   Normally you do not run this directly - dev\build-installer.ps1 calls it
#   as step 1 of the full installer build and passes -NoPause to skip the
#   "Press Enter" prompts below.
#
# Kept ASCII-only on purpose: this file is read by Windows PowerShell 5.1,
# which decodes BOM-less files as ANSI and would mangle non-ASCII output.
# =============================================

param(
    # Suppress the "Press Enter" prompts so dev\build-installer.ps1 can drive this
    # script unattended.
    [switch] $NoPause
)

# This script lives in KiwiMS_App\dev; the launcher inputs and outputs
# (dev\launcher\KiwiMS.Launcher.cs, resources\favicon.ico, KiwiMS.exe) are all relative to
# KiwiMS_App itself, so resolve and move to that parent directory.
$scriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$appRoot = Split-Path -Parent $scriptDir
Set-Location $appRoot

function Fail([string] $Message) {
    Write-Host ""
    Write-Host "[ERROR] $Message" -ForegroundColor Red
    if (-not $NoPause) { Read-Host "Press Enter to close" }
    exit 1
}

Write-Host "=============================================" -ForegroundColor Cyan
Write-Host "       Compiling KiwiMS.exe" -ForegroundColor Cyan
Write-Host "=============================================" -ForegroundColor Cyan
Write-Host ""

# The .NET Framework 4 C# compiler; 64-bit first, 32-bit as a fallback
$csc = @(
    (Join-Path $env:WINDIR 'Microsoft.NET\Framework64\v4.0.30319\csc.exe'),
    (Join-Path $env:WINDIR 'Microsoft.NET\Framework\v4.0.30319\csc.exe')
) | Where-Object { Test-Path $_ } | Select-Object -First 1
if (-not $csc) { Fail "C# compiler (csc.exe) of the .NET Framework 4 not found." }

$source = Join-Path $appRoot 'dev\launcher\KiwiMS.Launcher.cs'
if (-not (Test-Path $source)) { Fail "Launcher source not found: $source" }

# --- Version -----------------------------------------------------------------
# Read the app version from the single source of truth. The file version only accepts a
# numeric dotted version for the Win32 file-version resource, so strip any
# pre-release suffix (0.8.0-rc1 -> 0.8.0) before handing it over.
$versionPath = Join-Path $appRoot 'resources\version.txt'
if (-not (Test-Path $versionPath)) { Fail "Version file not found: $versionPath" }

$versionLine = Get-Content -Path $versionPath | Where-Object { $_ -match '^\s*version\s*=' } | Select-Object -First 1
if (-not $versionLine) { Fail "No 'version=' entry in $versionPath" }

$appVersion = ($versionLine -replace '^\s*version\s*=', '').Trim()
$fileVersion = if ($appVersion -match '^\d+(\.\d+){0,3}') { $Matches[0] } else { $null }
if (-not $fileVersion) { Fail "Could not parse a numeric version from '$appVersion'" }

Write-Host "Version: $appVersion (file version $fileVersion)" -ForegroundColor Gray
Write-Host "Starting compilation (console mode)..." -ForegroundColor Green
Write-Host ""

# --- Compile -----------------------------------------------------------------
$outputFile = Join-Path $appRoot 'KiwiMS.exe'
$before = if (Test-Path $outputFile) { (Get-Item $outputFile).LastWriteTimeUtc } else { [datetime]::MinValue }

# The version goes into the exe's file properties through assembly attributes,
# written next to the source for this build only
$versionSource = Join-Path ([System.IO.Path]::GetTempPath()) ("KiwiMS.Version." + [guid]::NewGuid().ToString("N") + ".cs")
@(
    "using System.Reflection;"
    "[assembly: AssemblyVersion(""$fileVersion"")]"
    "[assembly: AssemblyFileVersion(""$fileVersion"")]"
    "[assembly: AssemblyInformationalVersion(""$appVersion"")]"
) | Set-Content -Path $versionSource -Encoding ASCII

$compileError = $null
try {
    & $csc /nologo /target:exe /platform:anycpu /optimize+ /codepage:65001 `
        "/win32icon:$(Join-Path $appRoot 'resources\favicon.ico')" `
        "/out:$outputFile" `
        /reference:System.IO.Compression.dll `
        /reference:System.IO.Compression.FileSystem.dll `
        $source $versionSource
    if ($LASTEXITCODE -ne 0) { $compileError = "csc.exe exited with code $LASTEXITCODE" }
}
catch {
    $compileError = $_.Exception.Message
}
finally {
    Remove-Item $versionSource -Force -ErrorAction SilentlyContinue
}

# --- Result ------------------------------------------------------------------
if ($compileError) { Fail "Compilation failed: $compileError. See messages above." }
if (-not (Test-Path $outputFile)) { Fail "csc.exe produced no output file. See messages above." }
if ((Get-Item $outputFile).LastWriteTimeUtc -le $before) {
    Fail "KiwiMS.exe was not rewritten. See messages above."
}

# --- Folder dialog -------------------------------------------------------------
# KiwiMS.FolderDialog.exe, the folder picker app\logic\folder_picker.R starts:
# compiled here once instead of by PowerShell's Add-Type on every click. A
# windows application (/target:winexe), so no console window flashes up.
$dialogSource = Join-Path $appRoot 'dev\launcher\KiwiMS.FolderDialog.cs'
$dialogOutput = Join-Path $appRoot 'KiwiMS.FolderDialog.exe'
if (-not (Test-Path $dialogSource)) { Fail "Folder dialog source not found: $dialogSource" }
$dialogBefore = if (Test-Path $dialogOutput) { (Get-Item $dialogOutput).LastWriteTimeUtc } else { [datetime]::MinValue }
& $csc /nologo /target:winexe /platform:anycpu /optimize+ /codepage:65001 `
    "/win32icon:$(Join-Path $appRoot 'resources\favicon.ico')" `
    "/out:$dialogOutput" `
    $dialogSource
if ($LASTEXITCODE -ne 0) { Fail "Compiling the folder dialog failed: csc.exe exited with code $LASTEXITCODE." }
if (-not (Test-Path $dialogOutput) -or (Get-Item $dialogOutput).LastWriteTimeUtc -le $dialogBefore) {
    Fail "KiwiMS.FolderDialog.exe was not rewritten. See messages above."
}
# A windows application: PowerShell does not wait for it unless told to
$selfTest = Start-Process -FilePath $dialogOutput -ArgumentList "--selftest" -Wait -PassThru
if ($selfTest.ExitCode -ne 0) { Fail "KiwiMS.FolderDialog.exe failed its self-test (exit code $($selfTest.ExitCode))." }
Write-Host "[OK] KiwiMS.FolderDialog.exe has been created." -ForegroundColor Green

Write-Host ""
Write-Host "[OK] KiwiMS.exe has been created (version $fileVersion)." -ForegroundColor Green
Write-Host "     It is a normal console application (black window will appear)." -ForegroundColor Green
Write-Host ""
if (-not $NoPause) { Read-Host "Press Enter to close" }
exit 0
