# Packages: how the libraries of the platform reach a program

Dated 2026-11-29. What was run is said as measured; what was not run is said as not run.

A contributor to the widget editor, the newsletter designer, the accounting grid or the backend should clone **one** repository and build it. Today
the four of them carry git submodules (`lib/fsharp-wasm-core`, `lib/graphics`, `lib/runtime`, and in the case of the backend the compiler and the F# fork), and
`fsharp-wasm-graphics` needs the whole compiler checkout (`tools/fsharp-wasm`, with the F# fork inside it) just to read one file of the base library. The way out is
the one every .NET library takes: the libraries are packages on nuget.org, and a repository restores them. This page says what is there, what was found when a
program was built from packages, and what is left.

## What a package of the platform is

Two things in one file: the dll, for .NET, and the sources under `fable/`, which the front end's project cracker finds through the package's dll and compiles with the
program's own code (a program compiled by fsharp-wasm compiles the libraries it uses; a package is source for it). Three kinds, and the rules that make them work
together (decided and measured 2026-11-29):

1. **A library with sources** (`FSharp.Graphics.*`, `FSharp.Wasm.Data`, …): a project under `fable/` that the cracker reads. It names what it needs as a dependency
   of its package, like any NuGet package, and **includes no file of another repository by a path**: a path exists in a checkout and not in a package.
2. **The base library, `FSharp.Wasm.Core`**: its sources are not a project under `fable/` but a props file (`buildTransitive/FSharp.Wasm.Core.props`), which NuGet
   imports into the projects that reference the package **and into those that reference a package that depends on it**; for the compiler, which sets
   `FABLE_COMPILER_WASMGC`, the props file adds the library's files to the project's compile list (and the cracker puts them first, see below). A library that needs
   `Dictionary` or `Queue` (`FSharp.Graphics.Primitives`) names the base library as its dependency (`PrivateAssets="none"`, `ExcludeAssets="compile;runtime"`:
   the sources reach the program, a second `Dictionary` for .NET does not), so a program that references only the graphics packages has them.
3. **`FSharp.Wasm.Interop`**: the host-interop attributes (`[<Import>]`, `[<Export>]`, `nativeOnly`, module `Fable.Core`) as a compiled library and nothing else.
   The front end identifies them by their qualified names, so a reference is enough; a program compiled with the package and one compiled with the source file are
   the same module byte for byte. A library that declares host imports takes a `PackageReference` to it (`FSharp.Graphics.Canvas`), and a program that only
   declares a few imports needs this and not the whole base library (`fsharp-wasm-edge`'s Fastly guest, which takes `FSharp.Wasm.Core` with `FSharpWasmCoreOnly=Interop`
   today, can take the smaller package).

A checkout stays usable for the person who changes two repositories at once: `FSHARP_WASM_CORE_DIR` names a checkout of the base library, and the libraries are
then built against it (`FSharp.Math` imports its props file; the package reference is a matter of the pack only, `FSharpWasmCoreAsDependency`), never against both.

## What is on nuget.org (read from the flat container on 2026-11-29)

| packages | version |
| --- | --- |
| `FSharp.Wasm.Core`, `Data`, `Ui`, `Edit`, `Frame`, `Live`, `Graph`, `Icons`, `Actors`, `Design`, `Telemetry`, `Formula` | 0.1.0-preview and 0.1.1-preview (Core, Data, Edit read; the others are listed by the search API at 0.1.1-preview) |
| `FSharp.Wasm.Cli`, `FSharp.Wasm.Templates` | 0.1.0-preview and 0.1.1-preview |
| `FSharp.Math`, `FSharp.Graphics.Core`, `Primitives`, `Scene`, `SceneDsl`, `Render`, `Interact`, `Tea`, `Widgets`, `Canvas`, `Host`, `Charts`, `Icons`, and `GlyphAura` | 0.1.0-preview |
| `FSharp.Graphics.Charts.Live`, `FSharp.Graphics.Diagrams` | not published |
| `FSharp.Wasm.Interop` | in fsharp-wasm-core (pack, smoke test and release workflow carry it), not published |
| the browser runtime (`Browser.*`, `FSharpWasmRuntime`), the server layer (`FSharp.Wasm.Server`), `Amano.Tui` | not published (the runtime is on npm as `@fsharp-wasm/runtime` for its JavaScript; its F# bindings are not on NuGet) |

The graphics packages of 0.1.0-preview are older than the repository: they do not carry what was written since (the widgets' text editing, the interaction layer's
changes, charts on the data graph).

## What was found when a program was built from packages (2026-11-29)

The widget editor of `fsharp-wasm-ide`, a copy with its project references to `lib/` turned into package references, restored from a local feed (the packages of
the two repositories packed at version 0.2.0-local; nothing published) and an empty packages folder, compiled with the compiler of this repository.

1. **Fixed: the base library's sources came after the packages' sources.** The cracker's list is the sources of the packages, then those of the referenced projects,
   then the project's own; the props file of `FSharp.Wasm.Core` adds its files to the project, so they landed last. `FSharp.Graphics.Primitives` has a shape cache
   made of a `Dictionary` and a `Queue`; compiled before the base library its `Dictionary` is the BCL's, the front end turns its members into calls of a JavaScript
   Map (`has`, `set`, `delete`), and the back end refuses them (WGC008, WGC009). The cracker now puts the files of `FSharp.Wasm.Core` first (fsharp-wasm/Fable
   8617cba). `tests/Packages` has the case: a package whose sources use `Dictionary` and `Queue` and do not name the base library as a dependency, and a program
   that has the base library by its package. It fails without the change (the errors above) and passes with it.
2. **Fixed: `FSharp.Graphics.Canvas` included a file of the base library by an MSBuild property.** Its project file had `<Compile Include="$(FSharpWasmCoreDir)/Interop.fs" />`;
   the property exists in a source tree and not in a package, so the cracker looked for `fable_modules/FSharp.Graphics.Canvas…/$(FSharpWasmCoreDir)/Interop.fs` and
   stopped ("Source file … could not be found"). The decision: the attributes are a package of their own (`FSharp.Wasm.Interop`, above), not a source file that a
   props file hands out by default (that would have changed what every program gets). fsharp-wasm-core 12da967, fsharp-wasm-graphics 14aa669.
3. **Fixed: the nuspec of the graphics packages did not name `FSharp.Wasm.Core`.** Referencing it as a project breaks the .NET build (the project of the base
   library defines the BCL's `Dictionary` again, `FSharp.Graphics.Host` stops compiling: ambiguous overloads, tried and reverted 2026-11-29). A package reference with
   `ExcludeAssets="compile;runtime"` does not: it puts the dependency into the nuspec with the build assets (`include="…,BuildTransitive"`) and no dll. It
   needed the props file of the base library in `buildTransitive/` (in `build/` it applies to a project that references the package directly, not to one that
   gets it through another package). `FSharp.Graphics.Primitives` carries it, at the version of the package, and only when packing (a plain build under .NET needs no
   package of the base library, and the published 0.1.0-preview asks for another FSharp.Core than the repository uses).
4. **Fixed: a call of a generic function of a package file was never specialised** (found when 2 and 3 let the widget editor compile as far as `FSharp.Graphics.Tea`).
   `Cmd.none<'Msg>`, a generic module value, is kept as a global with an initialiser, and the call named a function that does not exist (`call $Cmd_Cmd_none`). The
   rule that a function of the core library is resolved by its module-qualified name and not specialised took every file under `fable_modules/` for the core library, so
   a package's files were treated differently from those of a referenced project, where the same program ran. `isPackageFile` names them; they are specialised at the call.
   `tests/Packages` has the case (`Fixture.Tea`): it fails without the change and passes with it (fsharp-wasm e27bd95).

**Result, 2026-11-29:** the widget editor of `fsharp-wasm-ide`, with its project references to `lib/` turned into package references (and no reference to the base
library at all), restored from a local feed (packages of the two repositories at 0.2.0-local, nothing published) into an empty packages folder, compiles with the
compiler of this repository to a module of 314 246 bytes that validates and exports what the page boots (`start`, `onResize`, `onPointer`, `onWheel`, `onKey`,
`frame`); the checkout build is 312 956 bytes. Built twice, from fresh packs, the two modules are byte-identical. What was *not* run: the module in a browser (the
e2e of the widget editor runs against the checkout build), and nothing was restored from nuget.org (the packages that the widget editor needs are not published at this version).

## What is left, in the order it has to happen

1. Release in dependency order, each tag waiting until the one below it is on nuget.org (the workflows already do that, and now also wait for `FSharp.Wasm.Core` and
   `FSharp.Wasm.Interop` in the graphics release): `FSharp.Wasm.*` of the base library (a new version: the repository has changed since 0.1.1-preview, the comparers of
   `Dictionary` among other things; the published sources were not checked against today's compiler, and when they were compiled next to a checkout of the library by
   mistake, `Dictionary` stopped at `IEqualityComparer.GetHashCode` (WGC009), which was not isolated), the graphics libraries and GlyphAura, the runtime's F# bindings as a
   package of their own (new), and then the repositories that consume them (the widget editor, the newsletter designer, the accounting grid, the backend) move their
   `ProjectReference`s under `lib/` to `PackageReference`s, with the checkout still usable (`FSHARP_WASM_CORE_DIR` and the others stay for the person who changes two
   repositories at once). **Publishing is the maintainer's to start** (a version on nuget.org cannot be taken back).
2. The three projects of the graphics repository that take a project of the base library by a path to `lib/fsharp-wasm-core` (`Icons`, `Charts.Live`, and the
   `Interop` of `Canvas` and `Wasm`) become package references once the base library is on nuget.org at the same version.
3. A smoke test that compiles a package-built program to WebAssembly (the one in `build/smoke-pack.sh` restores and runs under .NET only). Today the compiler's
   `tests/Packages` covers the mechanics with fixtures; the widget editor from a local feed was run by hand (above).
4. The compiler as a release binary or the dotnet tool (`FSharp.Wasm.Cli`, published) instead of the `tools/fsharp-wasm` submodule: after that
   `fsharp-wasm-graphics` has no submodule of the compiler and the F# fork.

What a contributor does once this is done: `git clone` one repository, `dotnet tool restore`, `dotnet build`, and `bash build/build.sh`. No submodules, no environment
variables.
