# Packages: how the libraries of the platform reach a program

Dated 2026-11-29, brought up to date 2026-12-25 (the sections say which). What was run is said as measured; what was not run is said as not run.

A contributor to an application of the platform should clone **one** repository and build it. On 2026-12-25 ten applications (the widget editor, the newsletter designer, the accounting grid,
SaaS, workflow, SCADA, the shop, medical, Lumen, the backend) carry two to seven git submodules each (`lib/fsharp-wasm-core`, `lib/graphics`, `lib/gui`, `lib/runtime`, `lib/wasmecto`; the backend also the
compiler and the F# fork), which a newcomer has to know to initialise, which drift against each other, and which make every team that wants to build on the platform clone five repositories first. The way out
is the one every .NET library takes: the libraries are packages on nuget.org, the glue is an npm package, and an application restores them. This page says what is there, what was found when a program was
built from packages, and what is left.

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

## What is on nuget.org (read from the flat container and the registration index on 2026-12-25, after the release)

Released on 2026-12-25 at one version, in dependency order, by the release workflows of the repositories (each waits until the ones below it are on nuget.org): **0.2.0-preview** (packed on a runner with SDK 11: it asks
for FSharp.Core 11.0.102, see finding 4 below; do not use it on SDK 10) and **0.2.1-preview** (FSharp.Core 10.0.100).

| packages | 0.2.1-preview |
| --- | --- |
| `FSharp.Wasm.*` of the base library: `Core`, `Interop`, `Data`, `Ui`, `Edit`, `Frame`, `Live`, `Graph`, `Persist`, `Store`, `Store.Files`, `Sim`, `Icons`, `Actors`, `Design`, `Formula` (and the libraries the other sessions added) | released (it was 0.1.1-preview of 2026-11-28 for twelve of them) |
| `FSharp.Math`, `FSharp.Graphics.*` (17 libraries) and `GlyphAura` | released |
| `FSharp.Gui`, `FSharp.Gui.Charts`, `FSharp.Gui.Brand` | released (first time) |
| `FSharpWasmRuntime`, `FSharpWasmRuntime.Store` | released (first time) |
| `Wasmecto` | released (first time) |
| `@fsharp-wasm/runtime` (npm) | 0.2.1-preview under the tag `next` (the workflow keeps `latest` on 0.1.0-preview for a prerelease); it carries `@fsharp-wasm/runtime/testing` |
| `FSharp.Wasm.Cli` (the compiler as a .NET tool), `FSharp.Wasm.Templates` | **not released yet**: 0.1.0-preview and 0.1.1-preview of 2026-11 are the newest; the compiler's CI on `develop` is green (`927af00`), its release is the next step |

Until 2026-12-25 an application could not be built from what was published: the packages were a month behind the repositories, and a third of what the applications use (the GUI layer, the stores, the test framework, the
runtime's bindings) was never packed at all. The graphics packages of 0.1.0-preview do not carry what was written since (the widgets' text editing, the interaction layer's changes, charts on the data graph).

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

## An application from packages, as measured on 2026-12-25

The SaaS application of `fsharp-wasm-saas`, a copy with its project references into `lib/` turned into package references by `tools/fw/to-packages.mjs` of the core (and the page and the end-to-end tests taking the glue
and their helper from `@fsharp-wasm/runtime` in `node_modules`), restored from a local feed of the five repositories packed at 0.2.0-local (`bash tools/fw/feed.sh`), into an empty NuGet packages folder:

- `dotnet build` of the tests: 8.9 s; the 77 suites under .NET pass;
- `fsharp-wasm src/Saas.Browser --outDir dist` compiles to a module that validates (767 030 bytes; the checkout build at the older pins of the repository: 638 214 bytes; the difference is five files of newer
  libraries, `Replica*.fs`, `Results.fs`, `Touch.fs`, which the packages carry and the pins did not);
- in Chromium, with the glue and the test helper from the npm package (packed from the runtime checkout): `tests/e2e/saas.mjs` 47 of 47, `tests/e2e/persist.mjs` 19 of 19.

What this found and fixed:

1. **The package of the base library gave a program too little.** The props file of `FSharp.Wasm.Core` (what NuGet imports into a program that has the package, and into one that has a package that depends on it) put only the
   `Collections` group of the library into the compile list; the project of the library, which is what a checkout build compiles, has every group (`Interop;Bcl;Option;Result;Collections;Lists;Math`). An application built from a
   checkout had `System.Math`, `Option` and the rest, and the same application from packages stopped at `System.Math.get_PI` in `FSharp.Graphics.Icons`. The default is every group now (`FSharpWasmCoreOnly` narrows it
   as before); `tests/Packages` passes on it (fsharp-wasm-core `9470b43`).
2. **The pack scripts forgot libraries.** The core's list of twelve missed `Persist`, `Store`, `Store.Files` and `Sim`; the graphics layer's pinned core packed from the old list and a dry run of its release failed on
   `FSharp.Wasm.Persist`. The scripts pack every project that says `IsPackable`, and the graphics pin of the core moved.
3. **Three layers were not packages at all** (the GUI layer, the runtime's bindings, Wasmecto), and the runtime kept its own copy of `Interop.fs` beside the library of the interop attributes that every other layer references;
   the copy is removed and both ways (a checkout of the core, the package) compile the counter demo to the same 34 364 bytes.

4. **The packages of 0.2.0-preview asked for FSharp.Core 11.0.102.** They were packed by the release workflows on a runner whose default SDK is 11, so every nuspec says `FSharp.Core (>= 11.0.102)`. The SaaS
   application restored from the real nuget.org on SDK 10.0.303 (FSharp.Core 10.1.303) built with a downgrade warning (NU1605) and stopped at run time with a `FileNotFoundException` for FSharp.Core 11.0.0.0
   (2026-12-25, an hour after the release). The pack scripts give `-p:FSharpCoreImplicitPackageVersion=10.0.100` now, as a property of the pack (it reaches every project of the pack, the layers below
   included); as a line in `Directory.Build.props` it made the CI of graphics and gui red, because a repository built with FSharp.Core 10.0.100 next to submodules built with 11 has two versions in one
   process. Measured: the six layers packed so (47 packages) carry FSharp.Core 10.0.100, and the SaaS application restored from that feed on SDK 10.0.303 with an empty cache passes its 77 suites. The
   0.2.0-preview packages stay on nuget.org (a version cannot be taken back; unlisting them is the maintainer's) and are replaced by 0.2.1-preview.

An application states a package and no version; the one version of the platform is a property (`FwVersion`) in the application's `Directory.Build.targets`, which `to-packages.mjs` writes with a `nuget.config` that reads
nuget.org and nothing else.

## For a contributor to a layer

Changing the core and an application in one go needs the application built against the core as it is on the disk. That is a feed, the way a .NET library is tried before it is released:

```bash
bash fsharp-wasm-core/tools/fw/feed.sh                      # packs the checkouts beside it (graphics, gui, runtime, wasmecto, glyph-aura) at 0.0.0-local.<time>
dotnet build -p:FwVersion=<what it printed> -p:RestoreAdditionalProjectSources=$HOME/.fsharp-wasm/feed
```

A layer that is not checked out is taken from nuget.org as the application would take it. (`feed.sh` was run on 2026-12-25 for the five repositories; the numbers are in its commit.)

## What is left, in the order it has to happen

1. **The compiler's release at the same version** (`release.yml` of this repository: the .NET tool `FSharp.Wasm.Cli` with the command `fsharp-wasm`, the templates, the binaries): its CI on `develop` is green; what is
   missing is the pull request to `main` and the run, which the maintainer starts. Everything below it is released (see above); the dry runs of 2026-12-25 and the real runs are in the commits that say so.
   An application's CI cannot drop the build of the compiler from source before this tool exists (a compiler of 2026-12-24 stops at `Math.Round` in `FSharp.Graphics.Canvas` of the released packages: measured with
   the older build of the CLI on this disk, 2026-12-25; the current `develop` compiles the same application to a valid module).
   **Measured 2026-12-25, all applications** (a clone of each `develop` with `to-packages.mjs --apply`, every project built with `dotnet build` against the released 0.2.1-preview packages, SDK 10.0.303, empty packages
   folder; the WebAssembly side and the end-to-end tests were run for the SaaS application only): the SaaS application, the newsletter designer, SCADA (8 projects of 8 tried), the shop, medical and Lumen build;
   **the widget editor and the workflow editor stop** at one error each (`WidgetEditor/View.fs(37,59)`: `Surface.view` is a `Scene` there; `Workflow.Editor/View.fs(288,46)`: expected `Msg`, found `Keyed`): both were
   pinned to older layers than the packages carry, and the newer `FSharp.Gui` names something the application's own module or union case also names (not verified which; F# reports the first error of a file). Each is an
   adaptation of the application, one by one, not a fault of the packages. Accounting was not touched (another session works there). The suites compiled to WebAssembly (shop, newsletter, workflow, medical, Lumen)
   need the runner of this repository (`tests/Wasm/run.mjs` with the host of `tests/HostInterop/host.mjs`) next to them; it is the compiler's own ABI, so it belongs with the compiler's release (an npm package), not copied into
   Wasmecto: not built yet.
2. **Move the applications** (the SaaS application is done in a local commit: restored from the released 0.2.1-preview packages on SDK 10 with an empty cache, 77 suites under .NET, a module of 837 777 bytes that validates, 47 + 19 checks in Chromium; it waits for the tool above for its CI) with `tools/fw/to-packages.mjs` (it lists what it leaves for hand work: the build scripts, the workflow, the README), one pull request per repository, each green in CI against nuget.org.
   The three scripts of `build/` (`compile.sh`, `env.sh`, `test.sh`) shrink to what the compiler's tool does (`dotnet tool restore`, `dotnet fsharp-wasm <project> --outDir dist`); the runner of the suites compiled to
   WebAssembly (`tests/Wasm/run.mjs` of this repository, 21 lines) has to travel with Wasmecto for the applications that have such suites (the shop, the newsletter designer, workflow).
3. The three projects of the graphics repository that take a project of the base library by a path (`Icons`, `Charts.Live`, and the `Interop` of `Canvas`) become package references once the base library is on nuget.org at
   the same version.
4. The compiler as a release binary or the dotnet tool instead of the `tools/fsharp-wasm` submodule: after that `fsharp-wasm-graphics` has no submodule of the compiler and the F# fork.

What a contributor does once this is done: `git clone` one repository, `dotnet tool restore`, `dotnet build`, `dotnet test`, `dotnet fsharp-wasm src/App --outDir dist`, `npm install`. No submodules, no environment variables.
