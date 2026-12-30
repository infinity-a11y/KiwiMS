# =============================================
# Puts the vendor-file converter into resources\converter
#
# KiwiMS ships rawbridge, an open-source program (Apache License 2.0) that
# reads the raw files of the instrument vendors. It is built from an unchanged
# upstream version in the fork github.com/infinity-a11y/rawbridge and
# published there with its licence texts and its source. This script accepts
# that one file only: the checksums below are part of KiwiMS.
#
# Does nothing when the right converter is already there. Normally you do not
# run this directly - dev\build-installer.ps1 does.
#
# For a new version: publish it in the fork, compare it with ProteoWizard
# (tests\testthat\test-raw-files.R), then change the three values below.
#
# Kept ASCII-only on purpose: Windows PowerShell 5.1 reads it as ANSI.
# =============================================

[CmdletBinding()]
param(
    # A copy of the zip file, for a computer without internet access.
    [string] $Zip
)

$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'   # the bar slows a download tenfold

$tag = 'kiwims-0.1.0-1'
$zipSha256 = 'c3b0432426291731863ee13357d11636534280423de06c61c2261cf5b92fa09f'
$exeSha256 = '9d575a8c76d3465634c5523a779aa8fd34df238570c1c2186b049b3878b49a55'

$name = 'rawbridge-0.1.0-x86_64-pc-windows-msvc'
$url = "https://github.com/infinity-a11y/rawbridge/releases/download/$tag/$name.zip"
$target = Join-Path (Split-Path -Parent $PSScriptRoot) 'resources\converter'
$files = 'rawbridge.exe', 'LICENSE', 'NOTICE', 'THIRD-PARTY-LICENSES.txt'

function Test-Converter {
    # The program may only be passed on together with its licence texts
    foreach ($file in $files) {
        if (-not (Test-Path (Join-Path $target $file))) { return $false }
    }
    $exe = Join-Path $target 'rawbridge.exe'
    return (Get-FileHash $exe -Algorithm SHA256).Hash -eq $exeSha256
}

if (Test-Converter) {
    Write-Host "Converter $tag is already in $target"
    return
}

$work = Join-Path ([IO.Path]::GetTempPath()) ([IO.Path]::GetRandomFileName())
New-Item -ItemType Directory $work | Out-Null
try {
    if (-not $Zip) {
        $Zip = Join-Path $work 'converter.zip'
        Write-Host "Downloading $url"
        [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
        Invoke-WebRequest $url -OutFile $Zip -UseBasicParsing
    }
    $hash = (Get-FileHash $Zip -Algorithm SHA256).Hash
    if ($hash -ne $zipSha256) {
        throw "Not the expected converter: $Zip has the SHA-256 $hash"
    }
    Expand-Archive $Zip $work
    New-Item -ItemType Directory $target -Force | Out-Null
    foreach ($file in $files) {
        Copy-Item (Join-Path $work "$name\$file") $target -Force
    }
}
finally {
    Remove-Item $work -Recurse -Force
}
if (-not (Test-Converter)) { throw "The converter in $target is not complete" }
Write-Host "Converter $tag is now in $target"
