
This is a simple F# type provider.  It has separate design-time and runtime assemblies.

Paket is used to acquire the type provider SDK and build the nuget package (you can remove this use of paket if you like)

## Design-time downloads

The provider uses the platform certificate store for HTTPS. If the editor rejects a certificate, inspect the server name, validity dates and chain of trust.

Service discovery and direct downloads of WSDL and XML schemas have these limits:

- Each download has 10 seconds for all redirects and the response body.
- The provider follows up to five redirects with the same scheme, host and port. For `listMethods` it accepts only HTTP 307 and 308.
- The provider rejects responses over 32 MiB. For larger documents, use local copies of the WSDL and its schemas.

`LoadXRoadInstance` keeps up to eight member lists and eight central service lists in memory per provider instance.
Set `ForceRefresh` to `true` to request fresh lists when the provider runs.

The provider reads local files directly. Local and inline WSDL can still refer to remote schemas.
For an offline build, use local copies of the WSDL and all referenced schemas.
Set each `schemaLocation` to a local path relative to the file that contains the reference.

## Building

    dotnet tool restore

    dotnet paket restore

    dotnet build -c release

    paket pack src\FSharp.Data.XRoad --version 0.0.1

Status: https://github.com/fsprojects/FSharp.TypeProviders.SDK/commit/6149ed507f15caa68a475808bcf5b3c2f52a4d34
