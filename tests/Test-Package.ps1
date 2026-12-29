#Requires -Version 7.4
# Run from the repository root after dotnet build -c Release.
# On Linux, pass -IsolateNetwork to disconnect builds and F# Interactive after restore.
param([switch]$IsolateNetwork)

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

function Assert-OnlyReference([string]$project, [string]$kind, [string]$include) {
    # Inspect the project before the SDK adds implicit references such as FSharp.Core.
    [xml]$xml = Get-Content -LiteralPath $project -Raw
    $references = @($xml.SelectNodes('//ItemGroup/*') | Where-Object LocalName -Like '*Reference')
    if ($references.Count -ne 1 -or $references[0].LocalName -ne $kind -or
        $references[0].GetAttribute('Include').Replace('\', '/') -ne $include) {
        throw "$project must declare exactly one reference: $kind '$include'."
    }
}

function Invoke-Consumer {
    if ($IsolateNetwork -and $env:RUNNER_ENVIRONMENT -eq 'github-hosted') {
        # Hosted Ubuntu can restrict user namespaces. Drop privileges before running dotnet.
        $uid = id -u
        $gid = id -g
        sudo -n /usr/bin/unshare --net --setgid $gid --setuid $uid -- `
            /usr/bin/env "HOME=$HOME" "PATH=$env:PATH" dotnet @args
    } elseif ($IsolateNetwork) {
        unshare --user --map-current-user --net dotnet @args
    } else {
        dotnet @args
    }
}

$fixture = "$PSScriptRoot/Package"
Assert-OnlyReference "$fixture/Contracts/Contracts.fsproj" PackageReference 'FSharp.Data.XRoad'
Assert-OnlyReference "$fixture/App/App.csproj" ProjectReference '../Contracts/Contracts.fsproj'

$version = '1.0.0-beta000'
$work = [IO.Directory]::CreateTempSubdirectory('xroad-').FullName
try {
    dotnet paket pack "$work/feed" --version $version

    Copy-Item "$fixture/Package.slnx", "$fixture/NuGet.Config", "$fixture/Interactive.fsx" $work
    foreach ($project in 'Contracts', 'App') {
        $destination = New-Item -ItemType Directory -Path "$work/$project"
        Copy-Item "$fixture/$project/*" $destination -Recurse -Exclude bin,obj
    }

    dotnet restore "$work/Package.slnx" "-p:XRoadVersion=$version" --configfile "$work/NuGet.Config" `
        --packages "$work/packages" --no-http-cache --disable-build-servers

    # Force the compiler to run twice against the same restored project.
    $build = @('build', "$work/Package.slnx", '-c', 'Release', "-p:XRoadVersion=$version",
               '--no-restore', '--no-incremental', '--disable-build-servers')
    foreach ($directory in $work, "$work/Contracts") {
        Push-Location -LiteralPath $directory
        try {
            Write-Host "Building from $directory"
            Invoke-Consumer @build
        }
        finally {
            Pop-Location
        }
    }

    $package = "$work/packages/fsharp.data.xroad/$version"
    if (Get-ChildItem "$package/typeproviders" -Recurse -Filter FSharp.Core.dll) {
        throw 'The provider must use the FSharp.Core assembly supplied by the compiler.'
    }

    # FSI loads the generated assembly into its own process. Exercise both compilation modes.
    $provider = "$package/typeproviders/fsharp41/netstandard2.1"
    $references = @("--reference:$provider/NodaTime.dll", "--reference:$provider/Optional.dll",
                    "--reference:$package/lib/netstandard2.1/FSharp.Data.XRoad.dll")
    Push-Location -LiteralPath $work
    try {
        Write-Host 'Testing the package with F# Interactive'
        Invoke-Consumer fsi @references --exec Interactive.fsx
        Write-Host 'Testing the package with F# Interactive --multiemit-'
        Invoke-Consumer fsi --multiemit- @references --exec Interactive.fsx
    }
    finally {
        Pop-Location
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
