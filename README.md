
This is a simple F# type provider.  It has separate design-time and runtime assemblies.

Paket is used to acquire the type provider SDK and build the nuget package (you can remove this use of paket if you like)

## Design-time downloads

The provider uses the platform certificate store for HTTPS. If the editor rejects a certificate, inspect the server name, validity dates and chain of trust.

Service discovery, `getWsdl`, and downloads of WSDL and XML schemas have these limits:

- Each download has 10 seconds for all redirects and the response body.
- The provider follows up to five redirects. Discovery and `getWsdl` redirects must stay on the original scheme, host and port.
- For `listMethods` and `getWsdl` requests, the provider accepts only HTTP 307 and 308 redirects.
- The provider rejects discovery and direct WSDL or schema responses over 32 MiB. This limit excludes multipart `getWsdl` responses.

`LoadXRoadInstance` keeps up to eight member lists and eight central service lists in memory per provider instance.
Set `ForceRefresh` to `true` to request fresh lists when the provider runs.

### Trust a self-signed HTTPS certificate

Get the SHA-256 fingerprint of the complete server certificate from the server administrator through a trusted channel.
Use 64 hexadecimal digits in either case. You can separate the byte pairs with colons.
Replace the example fingerprint and address with your own values.

```fsharp
type Registry = GenerateTypesUsingServiceDescription<
    "https://server.example.org:8443/registry.wsdl",
    TrustedServerCertificateSha256 = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef">
```

`LoadXRoadInstance` and `GenerateTypesUsingMetaService` accept the same parameter.
The exception covers only the original HTTPS host and port, including XML schemas from that address.
The certificate must match the host and the current date. The provider rejects any other certificate error.
If the platform trusts a replacement certificate, the provider accepts it even if the fingerprint changes.
An empty or omitted fingerprint uses platform trust alone.
Runtime `GetWsdlAsync` uses the certificate policy of the application's `HttpClient`.
Generated service calls also keep their own certificate policy. They never inherit the design-time exception.

## Schema origins

An origin consists of the scheme, host and effective port.
For example, `https://schemas.example.org` and `https://schemas.example.org:443` identify the same origin.
By default, a remote WSDL can load schemas from its original origin.
A `getWsdl` attachment can use the origin of the security server.
Local and inline WSDL files have no network access by default.

To allow additional origins, set `AllowedSchemaOrigins` on `GenerateTypesUsingServiceDescription`, `GenerateTypesFromString` or `GenerateTypesUsingMetaService`.

```fsharp
type Registry = GenerateTypesUsingServiceDescription<
    "Registry.wsdl",
    AllowedSchemaOrigins = "https://schemas.example.org, https://contracts.example.org:8443">
```

Separate HTTP or HTTPS origins with commas. Omit credentials, wildcards, paths, trailing slashes, queries and fragments.
Use the full host name or IP address. The provider rejects names that .NET silently rewrites, such as `loopback` for `localhost`.
The same permissions apply to every import, include and redirect during WSDL and schema downloads.
The provider blocks HTTPS downgrades even if the list includes the HTTP origin.
Additional origins use platform certificate validation and receive no credentials from the original server.
Remote documents cannot select local files. A local `SchemaBaseUri` lets a `getWsdl` attachment use relative file references.

## Offline builds

After you restore the project, you can build it offline with a local or inline WSDL and local XML schemas.
Leave `AllowedSchemaOrigins` empty to block remote schema references.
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
