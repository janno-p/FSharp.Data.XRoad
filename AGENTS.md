## Build and test

- From the root with .NET 11, run `dotnet tool restore` then `dotnet restore`. MSBuild invokes Paket during restore.
- For projects in the root solution, declare dependencies in `paket.dependencies` and each consuming project's `paket.references`. The `Tests` group has its own `FSharp.Core` pin.
- `dotnet test` builds and runs both test projects on `net11.0`, plus `net472` on Windows. `global.json` selects Microsoft.Testing.Platform. Use the full method name because some F# modules reuse test names:
  ```sh
  dotnet test --project tests/FSharp.Data.XRoad.Tests --filter-method 'FSharp.Data.XRoad.Serialization.Date.can serialize null date'
  ```
- For offline provider tests, follow `FSharp.Data.XRoad.Services.fs` in `tests/FSharp.Data.XRoad.Tests`: inline WSDL in `GenerateTypesFromString` exercises the provider at compile time.
- For long provider diagnostics such as `FS3033`, keep the full log and the build exit status while limiting each displayed line: `bash -o pipefail -c 'dotnet build 2>&1 | tee build.log | cut -c1-400'`.
- Live tests skip when `Host` is blank. Set it in the gitignored `tests/FSharp.Data.XRoad.DesignTime.Tests/appsettings.user.json` to use a security server that supports the `ee-dev` identifiers in `Library.fs`.
- To test the package in F# Interactive and the F# and C# consumers, run `dotnet build -c Release --no-restore` then `pwsh -NoProfile -File tests/Test-Package.ps1`. The isolated consumers in `tests/Package` use NuGet directly. `Contracts` references only the `FSharp.Data.XRoad` package; `App` references only `Contracts`.
- When the public runtime API must stay unchanged, run `pwsh -NoProfile -File tests/Test-ApiCompatibility.ps1 -Base <starting-commit>` on the final reviewed changes. It rebuilds both revisions for all three targets. Use focused tests during corrections; compare early only when a change could affect the runtime API.

## Type provider wiring

- `DesignTime` must compile runtime sources directly, except `FSharp.Data.XRoad.Runtime.fs`. The providers use `assemblyReplacementMap` to redirect generated references to `FSharp.Data.XRoad`.
- `DesignTime.Tests` compiles the same runtime sources and both providers. Mirror shared files and compile order in the affected `.fsproj` files, then run `pwsh -NoProfile -File tests/Test-ProviderSources.ps1`.
- For provider downloads, reuse the loopback fixtures, `providerDownloads` and `sensitiveReferences` in `tests/FSharp.Data.XRoad.DesignTime.Tests/Downloads.fs`. Before review, run `pwsh -NoProfile -File tests/Test-ProviderDownloads.ps1`.
- Both design-time projects compile the checked-in SDK sources under `paket-files/`. After editing `ProvidedTypes.fsi` or `ProvidedTypes.fs`, run `pwsh -NoProfile -File tests/Update-ProviderSdkPatch.ps1`.
- The runtime build stages design-time DLLs under `bin/Release/typeproviders/fsharp41/` for `src/FSharp.Data.XRoad/paket.template`.
- Trace WSDL generation from `XRoadServiceProvider` through `Schema.ProducerDescription.Load` to `Builder.buildServiceTypeMembers`. `Builder` emits the X-Road attributes that `Emit.getMethodMap` reads to build serializers for `Protocol.XRoadUtil.MakeServiceCall`.
- Runtime `GetWsdlAsync` uses `HttpClientTransport`. Generated service calls still use `WebRequestTransport` through `Protocol.XRoadUtil.MakeServiceCall`. Remove this note when [#28](https://github.com/janno-p/FSharp.Data.XRoad/issues/28) retires the old transport.

## Agent skills

### Skill customizations

Use the repo's `.agents/skills/<name>/` when present. Keep global skills as published.

Apply skill recommendations from `/retro` only after the user approves them. If the repo has no copy yet, copy the entire global skill directory there, including scripts and references, without symlinks. Edit only the repo copy.

### Issue tracker

Track issues and specs in GitHub Issues with `gh`. See `docs/agents/issue-tracker.md`.

### Triage labels

Use the five default triage roles as GitHub labels. See `docs/agents/triage-labels.md`.

### Domain docs

This single-context repo uses `GLOSSARY.md` and `docs/adr/` at the root. See `docs/agents/domain.md` before exploring the code.
