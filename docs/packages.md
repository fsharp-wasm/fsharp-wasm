# Packages: how the libraries of the platform reach a program

Dated 2026-11-29. What was run is said as measured; what was not run is said as not run.

A contributor to the widget editor, the newsletter designer, the accounting grid or the backend should clone **one** repository and build it. Today
the four of them carry git submodules (`lib/fsharp-wasm-core`, `lib/graphics`, `lib/runtime`, and in the case of the backend the compiler and the F# fork), and
`fsharp-wasm-graphics` needs the whole compiler checkout (`tools/fsharp-wasm`, with the F# fork inside it) just to read one file of the base library. The way out is
the one every .NET library takes: the libraries are packages on nuget.org, and a repository restores them. This page says what is there, what was found when a
program was built from packages, and what is left.

## What a package of the platform is

Two things in one file: the dll, for .NET, and the sources under `fable/`, which the front end's project cracker finds through the package's dll and compiles with the
program's own code (a program compiled by fsharp-wasm compiles the libraries it uses; a package is source for it). The exception is `FSharp.Wasm.Core`: its sources
are not a project under `fable/` but a props file (`build/FSharp.Wasm.Core.props`), which NuGet imports into every project that references the package; the
compiler sets `FABLE_COMPILER_WASMGC`, and the props file adds the library's files to the project's compile list.

## What is on nuget.org (read from the flat container on 2026-11-29)

| packages | version |
| --- | --- |
| `FSharp.Wasm.Core`, `Data`, `Ui`, `Edit`, `Frame`, `Live`, `Graph`, `Icons`, `Actors`, `Design`, `Telemetry`, `Formula` | 0.1.0-preview and 0.1.1-preview (Core, Data, Edit read; the others are listed by the search API at 0.1.1-preview) |
| `FSharp.Wasm.Cli`, `FSharp.Wasm.Templates` | 0.1.0-preview and 0.1.1-preview |
| `FSharp.Math`, `FSharp.Graphics.Core`, `Primitives`, `Scene`, `SceneDsl`, `Render`, `Interact`, `Tea`, `Widgets`, `Canvas`, `Host`, `Charts`, `Icons`, and `GlyphAura` | 0.1.0-preview |
| `FSharp.Graphics.Charts.Live`, `FSharp.Graphics.Diagrams` | not published |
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
2. **Not fixed: `FSharp.Graphics.Canvas` includes a file of the base library by an MSBuild property.** Its project file has
   `<Compile Include="$(FSharpWasmCoreDir)/Interop.fs" />`; the property exists in a source tree and not in a package, so the cracker looks for
   `fable_modules/FSharp.Graphics.Canvas…/$(FSharpWasmCoreDir)/Interop.fs` and stops ("Source file … could not be found"). The base library's props file includes
   `Interop.fs` only for a program that asks for it (`FSharpWasmCoreOnly`, the default is `Collections`). So a package of the graphics stack has to say, in a way a
   package can, that it needs the interop attributes: a dependency on `FSharp.Wasm.Core` and a default of the props file that includes `Interop` are the candidates.
   This needs a decision before it is written (it changes what every program gets by default).
3. **Not fixed: the nuspec of the graphics packages does not name `FSharp.Wasm.Core`.** Referencing it as a project (as the Icons package does for
   `FSharp.Wasm.Icons`) does put it in the nuspec, and it breaks the .NET build: the project of the base library defines the BCL's `Dictionary` again, and
   `FSharp.Graphics.Host` stops compiling (ambiguous overloads, tried and reverted 2026-11-29). With finding 1 fixed a program that references the base library
   itself works without it, so the rule for now is: **a program references `FSharp.Wasm.Core` itself**, as the template does.

After 1, the widget editor still does not compile from packages (it stops at 2). That has not been checked past that point.

## What is left, in the order it has to happen

1. Decide and fix 2 and 3 (the graphics packages' relation to the base library).
2. Pack and smoke-test the whole stack from a local feed as the CI of each repository does (`build/smoke-pack.sh` of the graphics repository restores three
   packages and runs under .NET; it does not compile anything with the compiler: a smoke test that compiles a package-built program to WebAssembly is what would have
   found 1 and 2 earlier, and is the next test to write there).
3. Release in dependency order, each tag waiting until the one below it is on nuget.org (the workflows already do that): `FSharp.Wasm.*` of the base library, the
   graphics libraries and GlyphAura (a new version: the published one is older than the repository), the runtime's F# bindings as a package of their own (new),
   and then the repositories that consume them move their `ProjectReference`s under `lib/` to `PackageReference`s, with the checkout still usable
   (`FSHARP_WASM_CORE_DIR` and the others stay for the person who changes two repositories at once). **Publishing is the maintainer's to start** (a version on
   nuget.org cannot be taken back).
4. The compiler as a release binary or the dotnet tool (`FSharp.Wasm.Cli`, published) instead of the `tools/fsharp-wasm` submodule: after that
   `fsharp-wasm-graphics` has no submodule of the compiler and the F# fork.

What a contributor does once this is done: `git clone` one repository, `dotnet tool restore`, `dotnet build`, and `bash build/build.sh`. No submodules, no environment
variables.
