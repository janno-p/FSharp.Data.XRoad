# F# type provider review

At [1565719](https://github.com/janno-p/FSharp.Data.XRoad/commit/15657192cd8871bad375ac9704bb4ca6f6614444), the project follows the main F# SDK patterns.
Keep the architecture. Fix the NuGet dependencies and HTTPS certificate validation before the next release.

## Release decisions after the review

Plan one breaking release from `main`. There is no interim package.
Keep Paket, the customized provider SDK, the separate assemblies and all three target frameworks.
Test the final NuGet package from an isolated F# project and a C# application that references its generated types.

| Current provider | Next release |
| --- | --- |
| `LoadXRoadInstance` | `XRoadInstance` |
| `GenerateTypesUsingServiceDescription` | `XRoadWsdl` |
| `GenerateTypesFromString` | `XRoadWsdlFromString` |
| `GenerateTypesUsingMetaService` | `XRoadService` |

Generate asynchronous operations with a `Task<T>` result, an `Async` suffix and an optional final `CancellationToken`.
Use request objects for complex messages and keep simple scalar inputs as direct arguments.
Migrate the buffered transport first. Handle streaming attachments separately.

Expose `XRoadFaultException` for business faults, `SoapFaultException` for SOAP faults and `XRoadProtocolException` for malformed responses.
Preserve `HttpRequestException` for transport failures and `OperationCanceledException` for cancellation.
Leave retry decisions to the application because repeating a service call can repeat its effects.

The migration guide must include compilable F# and C# examples for both versions where applicable.
Cover provider and member names, [optional values](adr/0001-use-fsharp-value-options-for-optional-elements.md), [XML dates and durations](adr/0002-preserve-xml-temporal-values.md), request objects and asynchronous calls.
Explain [HTTP ownership and trust](adr/0003-separate-runtime-and-design-time-http-configuration.md), [message inspection](http-message-inspection.md), offline builds and schema resolution.

## What works

- The [runtime assembly](../src/FSharp.Data.XRoad/FSharp.Data.XRoad.Runtime.fs#L3-L5) names the design-time DLL through [`TypeProviderAssembly`][attribute].
  The [design-time project](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.DesignTime.fsproj#L17-L36) compiles shared sources and the SDK in [template order][template].
  Both [providers][providers] use [`assemblyReplacementMap`][map] to direct generated references to the runtime DLL.
- [`LoadXRoadInstance`](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.DesignTime.fs#L140-L231) uses [erased types][erasure] for discovery. These types need no distinct runtime classes.
  [`AddMembersDelayed`][delay] defers discovery requests until callers explore the corresponding members. The provider documents its static parameters with `AddXmlDoc`.
- The [service provider](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.DesignTime.fs#L233-L324) generates [distinct .NET types][generation] that the serializer can inspect at runtime.
  It marks both the provider roots and results with [`isErased=false`][declaration].
  It uses the [compiler-supplied name][sample] and registers the outer type with `ProvidedAssembly.AddTypes`. The [SDK tests][nested] also attach nested types through their parents.
- The [offline tests](../tests/FSharp.Data.XRoad.Tests/FSharp.Data.XRoad.Services.fs#L199-L236) compile inline WSDL, inspect generated parameters and exercise SOAP serialization.
  The [discovery tests](../tests/FSharp.Data.XRoad.Tests/FSharp.Data.XRoad.XRoadServerTests.fs#L8-L29) use static members without a security server.

## Before the next release

### Declare the runtime dependencies

The [Paket template][package] uses the [recommended layout][layout] for `lib/` and `typeproviders/fsharp41/`.
The generated `.nuspec` lists only `FSharp.Core`.
The package places `Optional.dll` and `NodaTime.dll` beside the design-time DLL.
The [generated properties](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L865-L875) and [date types](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Wsdl.fs#L33-L51) also require them in the consumer project.

I installed the local package in a separate `net11.0` F# project with an isolated NuGet cache.
The project used `LoadXRoadInstance` and `GenerateTypesFromString` with an optional `xs:string` and a required `xs:date`.

| Explicit package references | Result |
| --- | --- |
| `FSharp.Data.XRoad` | FS3033: the compiler cannot find `Optional.Option<T>` |
| Add `Optional` 4.0.0 | FS3033: the compiler cannot find `NodaTime.OffsetDate` |
| Also add `NodaTime` 3.3.7 | The program compiles and runs. The application output contains no design-time DLL. |

These extra references explain the failure in the reviewed version. The planned release replaces both libraries.
Declare the final [runtime dependencies][dependencies] in the [template][package] and remove obsolete design-time copies.
The `netstandard2.0` runtime DLL also references `System.Reflection.Emit.ILGeneration` and `System.Reflection.Emit.Lightweight`. Include them for that target in a [dependency group][nuspec] if still required.
The template also bundles `FSharp.Core.dll` in each design-time folder. Follow the [F# 11 packaging target][pack] and exclude those copies because the host supplies it.

The [test project](../tests/FSharp.Data.XRoad.Tests/FSharp.Data.XRoad.Tests.fsproj#L10-L16) references the source project, so it gets dependencies that the package omits.
After [packing in CI](../.github/workflows/general.yml#L27-L49), [install the package][install] in a separate project and run this test with only `FSharp.Data.XRoad`.

### Validate certificates during discovery and schema downloads

The [design-time HTTP helper](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Http.fs#L16-L25) sets the [certificate callback][certificate] to always return `true`.
This affects discovery and [HTTPS downloads of WSDL and XML schemas](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Http.fs#L188-L194).
The compiler can generate types from a document whose source it cannot authenticate.
The [SOAP transport](../src/FSharp.Data.XRoad/FSharp.Data.XRoad.Protocol.fs#L85-L90) has separate certificate handling.

Use platform certificate validation. Avoid changing `ServicePointManager.SecurityProtocol` for the whole compiler or editor process.
For self-signed certificates, document the [host and port restrictions](adr/0003-separate-runtime-and-design-time-http-configuration.md).
Test that an untrusted certificate fails without an explicit exception.

### Assess the earlier async implementation

Treat [`origin/async` at `d643315`](https://github.com/janno-p/FSharp.Data.XRoad/tree/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92) (`2.0.0-alpha005`) as a reference.
Start from the agreed behavior on `main`. Reuse a change only if it simplifies the implementation and passes independent tests.
The [optional cancellation parameter][alpha-token] and [task result mapping][alpha-result] need coverage from both F# and C# consumers.

| Alpha behavior | Required test for the new implementation |
| --- | --- |
| The [design-time handler][alpha-http] accepts every server certificate. | Reject an untrusted certificate by default. Check the hostname and expiry even with a configured fingerprint. |
| The [document loader][alpha-files] sends file URIs to `HttpClient`. | Compile a local WSDL with nested relative imports and no network access. |
| The [runtime][alpha-call] checks HTTP success before reading the response body. | Surface a SOAP fault on HTTP 500 and keep its body readable for inspection. |
| The [multipart writer][alpha-parts] omits the closing `>` in the XML part’s `Content-ID`. | Match the multipart `start` parameter to the root part and read each attachment after response disposal. |
| The [generator][alpha-result] passes the XML operation name. The [runtime][alpha-call] appends `Async` to find the method. | Call renamed operations with colliding .NET names and confirm that each sends its original service code. |

I inspected the alpha sources and ran isolated .NET 11 examples for file URIs, HTTP 500 and multipart headers.
The examples reproduced the unsupported file scheme, the exception before SOAP parsing and the mismatched identifiers. I did not build the alpha branch.

## Reliability in editors and builds

### Resolve and refresh local service descriptions

[`Http.resolveUri`](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Http.fs#L196-L204) resolves relative files from the process working directory.
I ran a script with `GenerateTypesUsingServiceDescription<"service.wsdl">` from the directory that contained both files. It worked.
Launching the same script from the parent directory produced FS3033.
Resolve relative paths against [`TypeProviderConfig.ResolutionFolder`][folder]. Keep [relative XML schema imports](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Schema.fs#L896-L952) relative to their containing document.

The [service cache](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.DesignTime.fs#L243-L285) keys file input by type name, URI, language and filter.
In one F# Interactive session, I renamed `Record` to `Renamed` in the WSDL.
Reusing `Client` in another module still returned `Record`. A different type name returned `Renamed`.

- Track changes to the WSDL and its imported or included schemas. Evict affected entries when inputs change.
- For [hosts that support invalidation][capability], call [`Invalidate()`][invalidate] after eviction. Release file watchers when the provider is disposed.
- [F# Interactive and the command-line compiler][hosts] ignore that signal. Revalidate cached inputs on reuse and document how to trigger recompilation.

In a separate incremental build, MSBuild skipped `CoreCompile` after a WSDL edit with `<None Include="input.wsdl" />`.
Adding `<CustomAdditionalCompileInputs Include="input.wsdl" />` made the [F# build target][inputs] recompile on the next WSDL edit.
Document this item for local WSDL and XSD files.

### Generate stable names and useful errors

I reproduced these cases in F# Interactive with the dependencies present:

| Input | Observation | Recommendation |
| --- | --- | --- |
| Global XML types `A-B` and `A_B` in one namespace | FS3033: `duplicate entry 'A_B' in type index table` | Extend [member name allocation](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L60-L81) to [global types](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L536-L545). Preserve the XML names. |
| Namespace `http://test.x-road.eu/INFO` | `EuXRoadTestInfo` under `en-US`, `EuXRoadTestınfo` under `tr-TR` | Use invariant casing in [name generation](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L178-L197). |
| Inline `wsdl:definitions` without `targetNamespace` | FS3033: `Object reference not set to an instance of an object.` | Handle the [missing attribute](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Schema.fs#L1008-L1015) explicitly. Include the element and attribute in the [diagnostic][errors]. |

Generate PascalCase type and member names with invariant casing before filtering. Preserve the XML names in serialization metadata and documentation.
Resolve collisions with deterministic numeric suffixes, independent of declaration order.
`Filter` matches original WSDL operation names exactly, including case. An unknown name is an error.
If an operation generates `GetPerson2Async`, filtering out `GetPersonAsync` must leave the surviving name unchanged.

By default, generate usable operations and expose diagnostics for unsupported definitions.
With `Strict = true`, fail generation on errors in the selected operations and their dependencies.
Malformed XML and security failures always stop generation.

### Limit network work and resource use

The [discovery cache](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Http.fs#L47-L58) holds temporary files across provider instances.
Refresh creates another file. The code neither deletes old files nor explicitly disposes `file.OpenRead()`.
Use a [bounded cache][lifetime], dispose streams promptly and set request time limits that suit interactive use.
Document [offline builds][offline] with local copies of the WSDL and all referenced schemas. Even inline WSDL can [fetch imports](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Schema.fs#L911-L939).

## Scope and maintenance

On Linux with .NET SDK 11.0.100, the Release build and `dotnet paket pack` succeeded.
`dotnet test --no-restore` passed 98 tests. Six [live tests](../tests/FSharp.Data.XRoad.DesignTime.Tests/Library.fs#L36-L45) skipped because `Host` was blank.
With both extra references, the consumer also compiled for `netstandard2.0`, `netstandard2.1` and `net472`.
I ran the consumer on .NET 11 only. I did not test Windows, an editor or a live security server.

The [README](../README.md#L2-L16) points to a different SDK revision from the [recorded patch](FSharp.TypeProviders.SDK.patch#L1-L4).
The patch matches the checked-in sources. The generator relies on [constructor and setter visibility](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L879-L892) and [custom attributes on parameters](../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L1455-L1467).
Keep the [generated API tests](../tests/FSharp.Data.XRoad.Tests/FSharp.Data.XRoad.SimpleTypes.fs#L84-L106) and serialization tests when upgrading the SDK.
Update the README with the SDK source, an offline example and the package test. Consider [API snapshots][snapshots] for future changes to generated names.

[providers]: ../src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.DesignTime.fs
[package]: ../src/FSharp.Data.XRoad/paket.template#L25-L35
[alpha-token]: https://github.com/janno-p/FSharp.Data.XRoad/blob/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92/src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L1554-L1559
[alpha-result]: https://github.com/janno-p/FSharp.Data.XRoad/blob/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92/src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Builder.fs#L1586-L1634
[alpha-http]: https://github.com/janno-p/FSharp.Data.XRoad/blob/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92/src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Http.fs#L16-L17
[alpha-files]: https://github.com/janno-p/FSharp.Data.XRoad/blob/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92/src/FSharp.Data.XRoad.DesignTime/FSharp.Data.XRoad.Http.fs#L193-L208
[alpha-call]: https://github.com/janno-p/FSharp.Data.XRoad/blob/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92/src/FSharp.Data.XRoad/FSharp.Data.XRoad.Protocol.fs#L278-L292
[alpha-parts]: https://github.com/janno-p/FSharp.Data.XRoad/blob/d643315b4b91c8c61cf4d0522c9f4b23d16c4b92/src/FSharp.Data.XRoad/FSharp.Data.XRoad.Protocol.fs#L102-L130
[certificate]: https://learn.microsoft.com/en-us/dotnet/api/system.net.security.remotecertificatevalidationcallback
[nuspec]: https://learn.microsoft.com/en-us/nuget/reference/nuspec#dependency-groups
[inputs]: https://github.com/dotnet/fsharp/blob/41962ae27446e4097193a53125348e5b3a8d924c/src/FSharp.Build/Microsoft.FSharp.Targets#L280-L306
[erasure]: https://fsharp.github.io/fslang-spec/provided-types/#1631-generated-v-erased-types
[generation]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/guide.html#Erased-vs-Generative-Type-Providers
[declaration]: https://github.com/dotnet/fsharp/blob/41962ae27446e4097193a53125348e5b3a8d924c/src/Compiler/Checking/CheckDeclarations.fs#L3101-L3129
[sample]: https://github.com/fsprojects/FSharp.TypeProviders.SDK/blob/cb700059a4ce5d9e4ca8d852089c3cbd53d95992/examples/BasicProvider.DesignTime/BasicProvider.Provider.fs#L66-L91
[nested]: https://github.com/fsprojects/FSharp.TypeProviders.SDK/blob/cb700059a4ce5d9e4ca8d852089c3cbd53d95992/tests/GenerativeNestedTypesTests.fs#L25-L118
[attribute]: https://fsharp.github.io/fsharp-core-docs/reference/fsharp-core-compilerservices-typeproviderassemblyattribute.html
[template]: https://github.com/fsprojects/FSharp.TypeProviders.SDK/blob/cb700059a4ce5d9e4ca8d852089c3cbd53d95992/templates/content/basic/src/MyProvider.DesignTime/MyProvider.DesignTime.fsproj#L9-L30
[map]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/packaging.html#Assembly-Replacement-Map
[layout]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/packaging.html#NuGet-Package-Layout
[dependencies]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/packaging.html#Runtime-vs-Design-Time-Dependencies
[pack]: https://github.com/dotnet/fsharp/blob/41962ae27446e4097193a53125348e5b3a8d924c/src/FSharp.Build/Microsoft.FSharp.NetSdk.targets#L52-L147
[lifetime]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/technical-notes.html#Lifetime-of-type-provider-instantiations
[delay]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/providing-types.html#Delayed-Member-Generation
[errors]: https://learn.microsoft.com/en-us/dotnet/fsharp/tutorials/type-providers/creating-a-type-provider#exceptions-and-diagnostics-from-type-providers
[offline]: https://learn.microsoft.com/en-us/dotnet/fsharp/tutorials/type-providers/creating-a-type-provider#caching-schema-information
[folder]: https://fsharp.github.io/fsharp-core-docs/reference/fsharp-core-compilerservices-typeproviderconfig.html#ResolutionFolder
[invalidate]: https://fsharp.github.io/fsharp-core-docs/reference/fsharp-core-compilerservices-itypeprovider.html#Invalidate
[capability]: https://fsharp.github.io/fsharp-core-docs/reference/fsharp-core-compilerservices-typeproviderconfig.html#IsInvalidationSupported
[hosts]: https://learn.microsoft.com/en-us/dotnet/fsharp/tutorials/type-providers/creating-a-type-provider#invalidation
[snapshots]: https://fsprojects.github.io/FSharp.TypeProviders.SDK/guide.html#Cross-Targeting-Snapshot-Tests
[install]: https://learn.microsoft.com/en-us/nuget/create-packages/creating-a-package-dotnet-cli#test-package-installation
