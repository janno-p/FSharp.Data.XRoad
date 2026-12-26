#Requires -Version 7.4
# Run from the repository root after dotnet build -c Release.
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

$version = '1.0.0-beta000'
$work = [IO.Directory]::CreateTempSubdirectory('xroad-').FullName
try {
    dotnet paket pack "$work/feed" --version $version

    $fixture = "$PSScriptRoot/Package"
    Copy-Item "$fixture/Package.slnx", "$fixture/NuGet.Config" $work
    foreach ($project in 'Contracts', 'App') {
        $destination = New-Item -ItemType Directory -Path "$work/$project"
        Copy-Item "$fixture/$project/*" $destination -Recurse -Exclude bin,obj
    }

    dotnet build "$work/Package.slnx" -c Release "-p:XRoadVersion=$version" `
        "-p:RestoreConfigFile=$work/NuGet.Config" "-p:RestorePackagesPath=$work/packages" `
        -p:RestoreNoHttpCache=true --disable-build-servers

    $package = "$work/packages/fsharp.data.xroad/$version"
    if (Get-ChildItem "$package/typeproviders" -Recurse -Filter FSharp.Core.dll) {
        throw 'The provider must use the FSharp.Core assembly supplied by the compiler.'
    }

    $assets = Get-Content "$work/Contracts/obj/project.assets.json" -Raw | ConvertFrom-Json -AsHashtable
    foreach ($target in 'netstandard2.0', 'netstandard2.1', 'net472') {
        $reference = $assets.targets[$target]["FSharp.Data.XRoad/$version"]
        if ($reference.compile.Keys -notcontains "lib/$target/FSharp.Data.XRoad.dll") {
            throw "NuGet did not select the $target runtime assembly."
        }
        foreach ($dependency in 'System.Reflection.Emit.ILGeneration', 'System.Reflection.Emit.Lightweight') {
            if (($reference.dependencies.Keys -contains $dependency) -ne ($target -eq 'netstandard2.0')) {
                throw "$dependency should be a package dependency only for netstandard2.0 (checking $target)."
            }
        }
    }

    $output = "$work/App/bin/Release"
    if (Get-ChildItem $output -Recurse -Filter *.DesignTime.dll) {
        throw 'Design-time assemblies must stay out of the application output.'
    }

    dotnet "$output/net11.0/App.dll"
    if ($IsWindows) {
        & "$output/net472/App.exe"
    }
}
finally {
    Remove-Item -LiteralPath $work -Force -Recurse
}
