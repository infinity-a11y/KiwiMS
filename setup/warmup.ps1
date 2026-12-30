#-----------------------------#
# First-start warm-up
#-----------------------------#
# Run by the installer as the ORIGINAL (non-elevated) user.
#
# The first KiwiMS start after an install, and the first deconvolution, are an
# order of magnitude slower than every later one. Almost none of that is
# KiwiMS's own work: Windows Defender scans every DLL and package file the
# first time it is opened, and the disk cache is cold. Defender remembers files
# it has already cleared, so doing the same loads once here moves that wait
# into the installer's progress bar - where waiting is expected - instead of a
# terminal that looks hung or a spinner stuck on "Initializing".
#
# It loads exactly what a real start does, without serving the app or touching
# any data: app.R sources every module and attaches every package the UI uses,
# then the deconvolution worker's packages (unidecr) and the mzML reader (mzR).
#
# Never fatal. A warm-up that fails or times out only means the first start is
# slow again, so every failure is logged and the script always exits 0.
param(
    [string]$basePath,
    [string]$logFile,
    # Generous: on a cold VM the R side alone took ~70 s. A step still running
    # after this is stopped, so the installer can never hang on it. A parameter
    # only so the timeout path can be tested.
    [int]$timeoutSec = 300
)

$ErrorActionPreference = "Continue"
$ProgressPreference = "SilentlyContinue"

function Write-WarmupLog([string] $Message) {
    try { "[$(Get-Date -Format 'HH:mm:ss')] $Message" | Add-Content -LiteralPath $logFile -Encoding utf8 }
    catch { Write-Verbose "Log line not written: $($_.Exception.Message)" }
}

function Stop-Tree($proc) {
    try { & taskkill.exe /PID $proc.Id /T /F 2>&1 | Out-Null }
    catch { Write-Verbose "Process tree not stopped: $($_.Exception.Message)" }
}

# bin\x64 directly, as the launcher does: bin\Rscript.exe is a stub that only
# starts this one through cmd.exe.
$rscript = Join-Path $basePath "R-Portable\bin\x64\Rscript.exe"
$outFile = Join-Path $env:TEMP "kiwims_warmup_r_out.txt"
$errFile = Join-Path $env:TEMP "kiwims_warmup_r_err.txt"

Write-WarmupLog "INFO: First-start warm-up started."

# Same isolation the launcher sets up (see KiwiMS_App\dev\launcher\KiwiMS.Launcher.cs),
# so this loads the same files from the same places a real start does.
$env:R_HOME = Join-Path $basePath "R-Portable"
$env:RENV_CONFIG_AUTO_SNAPSHOT = "FALSE"
$env:RENV_CONFIG_SYNCHRONIZED_CHECK = "FALSE"
$env:RENV_CONFIG_SANDBOX_ENABLED = "FALSE"

if (-not (Test-Path $rscript)) {
    Write-WarmupLog "WARN: R warm-up skipped, $rscript not found."
    exit 0
}

$rCmd = "invisible(source('app.R')); " +
"suppressMessages({library(DBI); library(RSQLite); library(data.table); " +
"loadNamespace('unidecr'); loadNamespace('mzR')})"

$timer = [System.Diagnostics.Stopwatch]::StartNew()
try {
    $proc = Start-Process -FilePath $rscript `
        -ArgumentList "--no-save --no-restore -e `"$rCmd`"" `
        -WorkingDirectory $basePath -NoNewWindow -PassThru `
        -RedirectStandardOutput $outFile -RedirectStandardError $errFile
    # Windows PowerShell only reports ExitCode for a -PassThru process whose
    # handle was read while it was still running.
    $null = $proc.Handle
    if ($proc.WaitForExit($timeoutSec * 1000)) {
        Write-WarmupLog ("INFO: R warm-up finished after {0:N1} s (exit {1})." -f
            $timer.Elapsed.TotalSeconds, $proc.ExitCode)
        if ($proc.ExitCode -ne 0) {
            Get-Content $errFile -Tail 15 -ErrorAction SilentlyContinue |
                ForEach-Object { Write-WarmupLog "  $_" }
        }
    }
    else {
        Stop-Tree $proc
        Write-WarmupLog "WARN: R warm-up still running after $timeoutSec s and was stopped."
        Get-Content $errFile -Tail 8 -ErrorAction SilentlyContinue |
            ForEach-Object { Write-WarmupLog "  $_" }
    }
}
catch { Write-WarmupLog "WARN: R warm-up not started: $($_.Exception.Message)" }

Remove-Item (Join-Path $env:TEMP "kiwims_warmup_*.txt") -Force -ErrorAction SilentlyContinue

Write-WarmupLog ("INFO: First-start warm-up done after {0:N1} s." -f $timer.Elapsed.TotalSeconds)
exit 0
