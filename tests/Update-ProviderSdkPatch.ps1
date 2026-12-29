#Requires -Version 7.4

# After editing the SDK, run this script to restore CRLF and regenerate the patch.
# -Check reads the working files without changing them. Both modes use a private Git index.
param([switch]$Check)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

$root = Split-Path -Parent $PSScriptRoot
$sdk = 'paket-files/fsprojects/FSharp.TypeProviders.SDK/src'
$patch = 'docs/FSharp.TypeProviders.SDK.patch'
# Git blob IDs after the normalization described in the patch header.
$baseline = @{
    "$sdk/ProvidedTypes.fs"  = '0236081b2853886a264655728d724e62b1455ded'
    "$sdk/ProvidedTypes.fsi" = '6f2b7b708fd0e256219ac91d8ff81e7789a4bf5f'
}
$paths = [string[]]$baseline.Keys
$work = [IO.Directory]::CreateTempSubdirectory('xroad-sdk-').FullName
$index = $env:GIT_INDEX_FILE
Push-Location -LiteralPath $root
try {
    $env:GIT_INDEX_FILE = Join-Path $work 'index'
    if ($Check) {
        git -c core.autocrlf=false add --force -- @paths
        $candidate = Join-Path $root $patch
    } else {
        # Recover the upstream files offline from the last committed SDK and its patch.
        git read-tree HEAD
        $candidate = Join-Path $work 'sdk.patch'
        git show "HEAD:$patch" > $candidate
    }

    git apply --cached --reverse --whitespace=nowarn $candidate
    foreach ($path in $paths) {
        if ((git rev-parse ":$path") -cne $baseline[$path]) {
            throw "Reversing the SDK patch did not recover the baseline for $path. Run tests/Update-ProviderSdkPatch.ps1 after SDK edits."
        }
    }

    if (!$Check) {
        foreach ($path in $paths) {
            $file = Join-Path $root $path
            $text = [IO.File]::ReadAllText($file).ReplaceLineEndings("`r`n")
            $encoding = [Text.UTF8Encoding]::new($path.EndsWith('.fsi'))
            [IO.File]::WriteAllText($file, $text, $encoding)
        }
        $header = Get-Content -LiteralPath $candidate -TotalCount 4
        git -c core.autocrlf=false diff --full-index --no-color --no-ext-diff --src-prefix=a/ --dst-prefix=b/ -- @paths > "$work/diff"
        $diff = [IO.File]::ReadAllText("$work/diff").ReplaceLineEndings("`r`n")
        [IO.File]::WriteAllText($candidate, ($header -join "`r`n") + "`r`n" + $diff)
    }

    # Git can apply a text patch even when its index lines contain stale blob IDs.
    git apply --cached --whitespace=nowarn $candidate
    $lines = Get-Content -LiteralPath $candidate
    foreach ($path in $paths) {
        $current = git hash-object --no-filters -- $path
        if ((git rev-parse ":$path") -cne $current -or
            $lines -cnotcontains "index $($baseline[$path])..$current 100644") {
            throw "The SDK patch does not match $path. Run tests/Update-ProviderSdkPatch.ps1."
        }
    }
    if (!$Check) { Copy-Item -LiteralPath $candidate -Destination $patch }
    Write-Host "The SDK patch matches both baseline files and both working files."
}
finally {
    $env:GIT_INDEX_FILE = $index
    Pop-Location
    Remove-Item -LiteralPath $work -Recurse -Force
}
