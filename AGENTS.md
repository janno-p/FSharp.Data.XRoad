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
- To verify the package and generated F# and C# contracts, run `dotnet build -c Release --no-restore` then `pwsh -NoProfile -File tests/Test-Package.ps1`. The isolated consumers in `tests/Package` use NuGet directly. `Contracts` references only the `FSharp.Data.XRoad` package; `App` references only `Contracts`.
- When the public runtime API must stay unchanged, run `pwsh -NoProfile -File tests/Test-ApiCompatibility.ps1 -Base <commit>`. It builds the trusted Git revision and the working tree and compares all three targets.

## Type provider wiring

- `DesignTime` must compile runtime sources directly, except `FSharp.Data.XRoad.Runtime.fs`. The providers use `assemblyReplacementMap` to redirect generated references to `FSharp.Data.XRoad`.
- `DesignTime.Tests` compiles the same runtime sources and both providers. Mirror shared file additions and compile order in all affected `.fsproj` files. For provider tests with local HTTP or HTTPS fixtures, see `Downloads.fs`.
- `ProvidedTypes.fsi` and `ProvidedTypes.fs` under `paket-files/` are checked-in SDK sources. Both design-time projects compile them.
- The runtime build stages design-time DLLs under `bin/Release/typeproviders/fsharp41/` for `src/FSharp.Data.XRoad/paket.template`.
- Trace WSDL generation from `XRoadServiceProvider` through `Schema.ProducerDescription.Load` to `Builder.buildServiceTypeMembers`. `Builder` emits the X-Road attributes that `Emit.getMethodMap` reads to build serializers for `Protocol.XRoadUtil.MakeServiceCall`.

## Agent skills

### Issue tracker

Track issues and specs in GitHub Issues with `gh`. See `docs/agents/issue-tracker.md`.

### Triage labels

Use the five default triage roles as GitHub labels. See `docs/agents/triage-labels.md`.

### Domain docs

This single-context repo uses `GLOSSARY.md` and `docs/adr/` at the root. See `docs/agents/domain.md` before exploring the code.
