#Requires -Version 7.4

<#
.SYNOPSIS
Compare the public runtime API of the working tree with a local Git revision.

.DESCRIPTION
Builds both versions in Release mode. The check fails for added or removed
public API members and renamed parameters on any of the three runtime targets.

.PARAMETER Base
A trusted commit, tag or branch. The check runs the build from that revision.

.EXAMPLE
pwsh -NoProfile -File tests/Test-ApiCompatibility.ps1 -Base HEAD
#>
param(
    [Parameter(Mandatory)]
    [ValidateNotNullOrEmpty()]
    [string]$Base
)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

function Build-Runtime {
    dotnet tool restore
    # The runtime build also invokes the design-time project.
    dotnet restore --disable-build-servers
    dotnet build src/FSharp.Data.XRoad -c Release --no-restore --disable-build-servers
}

$root = Split-Path -Parent $PSScriptRoot
$commit = git -C $root rev-parse --verify --end-of-options "${Base}^{commit}"
$work = [IO.Directory]::CreateTempSubdirectory('xroad-api-').FullName
Push-Location -LiteralPath $root
try {
    $baseline = Join-Path $work 'baseline'
    $archive = Join-Path $work 'baseline.zip'
    git archive --format=zip "--output=$archive" $commit
    [IO.Compression.ZipFile]::ExtractToDirectory($archive, $baseline)

    Write-Host "Building baseline $commit"
    Set-Location -LiteralPath $baseline
    Build-Runtime

    Write-Host 'Building the working tree'
    Set-Location -LiteralPath $root
    Build-Runtime
    dotnet msbuild tests/ApiCompatibility.proj -nologo "-p:BaselineRoot=$baseline"
}
finally {
    Pop-Location
    Remove-Item -LiteralPath $work -Recurse -Force
}
