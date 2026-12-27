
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

## Offline builds

After you restore the project, you can build it offline with a local or inline WSDL and local XML schemas.
The provider reads the files directly and blocks remote schema references.
The [F# example](tests/Package/Contracts/Contracts.fs) uses both forms with the same [local schemas](tests/Package/Contracts/schemas).
For incremental builds, list the local WSDL and every XSD in the F# project as `CustomAdditionalCompileInputs`.
This tells MSBuild to run the compiler when one of those files changes.

The compiler supplies a resolution folder, usually the project directory.
The provider uses this folder for relative WSDL paths and relative `schemaLocation` values in inline WSDL.
In a WSDL or XSD file, each relative `schemaLocation` starts from the directory of that file.
If an import omits `schemaLocation`, the provider looks for the namespace in the available schemas.
It never downloads a namespace identifier.

If a `getWsdl` attachment contains relative references, set `SchemaBaseUri` on `GenerateTypesUsingMetaService`.
Use an absolute URI such as `file:///contracts/` and keep the final `/` for a directory.
The base URI grants no network access.

## Building

    dotnet tool restore

    dotnet paket restore

    dotnet build -c release

    paket pack src\FSharp.Data.XRoad --version 0.0.1

Status: https://github.com/fsprojects/FSharp.TypeProviders.SDK/commit/6149ed507f15caa68a475808bcf5b3c2f52a4d34
