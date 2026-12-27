#-----------------------------#
# Script Initialization
#-----------------------------#
param(
    [string]$basePath,
    [string]$userDataPath,
    [string]$envName,
    [string]$logFile,
    [string]$installScope
)

$ErrorActionPreference = "Stop"
$ProgressPreference = "SilentlyContinue"

# Logs why a step failed and exits with 1, which the installer reports
# (setup_script.iss, CurStepChanged). Not Write-Error: under "Stop" that ends
# the script by itself, before a line after it runs. Nor may Stop-Transcript
# end it, which fails when the transcript never started.
function Stop-WithError([string] $Message) {
    Write-Host "ERROR: $Message"
    try { Stop-Transcript | Out-Null }
    catch { Write-Verbose "No transcript to stop: $($_.Exception.Message)" }
    exit 1
}

#-----------------------------#
# Start Logging
#-----------------------------#
try {
    if (Test-Path -LiteralPath $logFile) {
        Remove-Item -LiteralPath $logFile -Force -ErrorAction SilentlyContinue
    }

    Start-Transcript -LiteralPath $logFile -Force | Out-Null
    Write-Output "### Starting fresh log at $(Get-Date)"
    Write-Output "### Configuring setup (config.ps1)"
    Write-Output "basePath:     $basePath"
    Write-Output "userDataPath: $userDataPath"
    Write-Output "envName:      $envName"
    Write-Output "logFile:      $logFile"
    Write-Output "installScope: $installScope"
}
catch {
    Stop-WithError "Failed to initialize logging: $($_.Exception.Message)"
}

#-----------------------------#
# Administrator Rights Check
#-----------------------------#
try {
    $isElevated = ([Security.Principal.WindowsPrincipal] [Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)

    if ($installScope -eq "allusers") {
        if (-not $isElevated) {
            Stop-WithError "System-wide installation requires administrator rights."
        }
        Write-Output "Running elevated → system-wide mode OK"
    }
    else {
        Write-Output "Running in current-user mode (elevation not required)"
    }
}
catch {
    Stop-WithError "Privilege check failed: $($_.Exception.Message)"
}

#-----------------------------#
# Create User Data Directory
#-----------------------------#
try {
    if (-not (Test-Path -LiteralPath $userDataPath)) {
        New-Item -ItemType Directory -Path $userDataPath -Force | Out-Null
        Write-Output "Created KiwiMS directory: $userDataPath"
    }
    # A file of that name passes both of the above
    if (-not (Test-Path -LiteralPath $userDataPath -PathType Container)) {
        throw "$userDataPath is not a folder"
    }
}
catch {
    Stop-WithError "Creating User Data directory failed: $($_.Exception.Message)"
}

#-----------------------------#
# Finalize Configuration
#-----------------------------#
Write-Output "Config complete"
exit 0