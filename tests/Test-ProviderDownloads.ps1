#Requires -Version 7.4

$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true

# The repository's global.json selects Microsoft.Testing.Platform.
Push-Location -LiteralPath (Split-Path -Parent $PSScriptRoot)
try {
    # The test runner intersects different filter kinds. Use method filters for both selections.
    dotnet test --no-restore --project tests/FSharp.Data.XRoad.DesignTime.Tests `
        --filter-method 'FSharp.Data.XRoad.DesignTime.Tests.Downloads.*' `
        --filter-method 'FSharp.Data.XRoad.DesignTime.Tests.Library.Service discovery reads the SOAP part identified by the multipart start parameter' `
        --zero-tests-policy strict
}
finally {
    Pop-Location
}
