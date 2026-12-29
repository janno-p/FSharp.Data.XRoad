#Requires -Version 7.4

# F# compiles files in order. Compare the evaluated Compile items for every
# target so linked files, imports and conditional items count too.
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

& "$PSScriptRoot/Update-ProviderSdkPatch.ps1" -Check

$root = Split-Path -Parent $PSScriptRoot
$provider = 'src/FSharp.Data.XRoad.DesignTime'
$tests = 'tests/FSharp.Data.XRoad.DesignTime.Tests'

function Get-SharedSources($project, $items) {
    foreach ($item in $items) {
        $file = [IO.Path]::GetRelativePath($root, $item.FullPath).Replace('\', '/')
        if ($project -eq $provider -and $file -eq "$provider/AssemblyInfo.fs") { continue }
        if ($project -eq $tests -and $file -like 'tests/*') { continue }
        $file
    }
}

foreach ($configuration in 'Debug', 'Release') {
    $expected = $null
    foreach ($project in $provider, $tests) {
        $options = (Join-Path $root $project), '-nologo', "-p:Configuration=$configuration"
        $frameworks = dotnet msbuild @options -getProperty:TargetFrameworks
        if (!$frameworks) { throw "No target frameworks found in $project ($configuration)." }

        foreach ($framework in $frameworks.Split(';')) {
            $label = "$project ($configuration, $framework)"
            $items = dotnet msbuild @options "-p:TargetFramework=$framework" -getItem:Compile | ConvertFrom-Json
            $sources = @(Get-SharedSources $project $items.Items.Compile)
            if (!$sources.Count) { throw "No shared Compile items found in $label." }
            Write-Host "$label has $($sources.Count) shared sources."

            if ($null -eq $expected) {
                $expected = $sources
                $baseline = $label
                continue
            }

            for ($i = 0; $i -lt [Math]::Max($expected.Count, $sources.Count); $i++) {
                $want = $expected[$i] ?? '<end of list>'
                $actual = $sources[$i] ?? '<end of list>'
                if ($want -cne $actual) {
                    throw "Shared Compile item $($i + 1) differs. $baseline has '$want'. $label has '$actual'."
                }
            }
        }
    }
}
