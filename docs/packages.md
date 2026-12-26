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

## What is on nuget.org (read from the flat container and the registration index on 2026-12-26, after the release of 0.2.3-preview)

**0.2.3-preview, 2026-12-26** (the maintainer's go: "publish"): every layer and the compiler at one version again, from `main` after the pull requests of that day: core and GlyphAura, then graphics, Wasmecto and the runtime (NuGet, and npm under `next`), then the GUI and the compiler tool. It carries the standard libraries of `develop` that 0.2.1 lacked (`FSharp.Wasm.Qr`, `Info`, `Info.Markdown`, `Registers`, ...), the layers without submodules, and the compiler fix of the `List`, `Array` and `Seq` functions that core 0.2.3 needs (without it every WebAssembly build of a program on core 0.2.3 failed in `Seq2.fs`, `distinctBy`, WGC008). Measured from an empty package cache against the released packages and tool: the GUI's 53 suites under .NET and 53 as WebAssembly GC, the SaaS demo's 77 suites and its module (853 256 bytes, the size the latest layers with a checkout of the compiler gave before the release). Each release workflow ran as a dry run on `main` first and then with the version; all are read from the run (GitHub release and push to nuget.org: success).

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
| `FSharp.Wasm.Cli` (the compiler as a .NET tool, command `fsharp-wasm`), `FSharp.Wasm.Templates`, `WasmGc` | released at 0.2.1-preview (2026-12-25, the run of `release.yml` on `main` `5b2f7fc`) and **0.2.2-preview** (the same day, `main` `c369f09`; both smoke tests green, pushed to nuget.org and GitHub Packages; 0.2.2 carries the fix of a package function named like a core function, which 0.2.1 lacks) |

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

## Versions on `main`, the latest state on `develop` and on your disk (2026-12-26)

The rule is AGENTS.md section 16: a repository names what it builds with by version, so that a change of a layer reaches it only in its own commit that raises the version; `develop`, on a disk and in CI, is built
against the latest state of the layers, so that the same errors show in both. One script does it for both, `tools/fw/latest.sh` of the core:

```bash
eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"    # packs the layers beside (core, GlyphAura, graphics, GUI, runtime, Wasmecto) into ~/.fsharp-wasm/feed at 0.0.0-local.<time>
dotnet build; bash build/test.sh                                   # as usual: FwVersion and RestoreAdditionalProjectSources now name the feed; FW_WASM names a compiler checkout beside
npm install && bash ../fsharp-wasm-core/tools/fw/latest.sh link    # the glue of the runtime checkout in place of the npm package
```

`--fetch` clones the layers that are not beside (their develop, shallow), which is what CI does. The repository you stand in is not packed, and neither are the layers that build on it (standing in graphics, the GUI is left
out). Every CI has two legs (`tools/fw/with-latest.mjs`): `pinned` is the only one on `main` and on a pull request into `main`, `latest` is the other branches.

Measured on 2026-12-26: from the SaaS application, `latest.sh` packed the six layers into 55 packages in 4 minutes; the application built against them from an empty package cache and its 77 suites passed. Its module
compiled with a checkout of the compiler (853 256 bytes) and **did not compile with the released tool 0.2.2-preview** (`Seq2.fs`, `distinctBy`, WGC008): the latest libraries use what the compiler has fixed since. A latest
library with the released compiler is therefore not a state worth testing, locally the compiler is the checkout beside (`FW_WASM`), and in CI, where building the compiler is an hour, a red latest leg of a wasm job
that says this is the signal to release the compiler.

## What is left, in the order it has to happen

1. **Done, 2026-12-25: the compiler's release** (`FSharp.Wasm.Cli` 0.2.1-preview). The first application on it is the SaaS application (`fsharp-wasm-saas` `d83b028`): no submodules, the compiler is the tool of
   `.config/dotnet-tools.json`; from an empty home and an empty NuGet cache `bash build/build.sh` builds the module in 42 s (837 777 bytes, validates), the 77 suites pass under .NET and 47 + 19 checks pass in Chromium;
   its CI on that commit is green (both jobs) and no longer builds the compiler from source.
2. **The applications.** Moved to packages on 2026-12-25, each with the tool (`tools/fw/to-packages.mjs` of the core), measured on the released 0.2.1-preview packages and tool (SDK 10.0.303, an empty packages
   folder), CI green on the full SHA, develop merged to `main` by pull request: **SaaS** (77 suites; module 837 777 bytes; 47 + 19 checks in Chromium), **medical** (35 suites under .NET and as WebAssembly GC),
   **Lumen** (30 + 30 suites; 35, 51 and 19 checks in Chromium; the committed `public/lumen.wasm` rebuilt with the released tool), **the shop** (35 + 35 and 23 suites; module 556 139 bytes; 31 checks),
   **workflow** (77 + 77 suites; module 716 482 bytes; 46 checks), **SCADA** (145 + 145 suites; three demos of 104 006, 411 085 and 1 117 342 bytes), **the widget editor** (the scripted session's 103 checks; module
   758 434 bytes; 73 + 53 checks in Chromium). The tool lists what is left for hand work, which was the README and, twice, a name: the newer layers carry names that an opened namespace puts in front of an
   application's own (`FSharp.Wasm.Edit.Keyed.Moved` against the workflow editor's `Moved`; the module `FSharp.Gui.Surface` against the widget editor's `Surface`, renamed `DesignSurface`). **The newsletter
   designer** moved last, on the tool 0.2.2-preview: its module did not validate with 0.2.1 (a package function named `append` was taken for the list's, see STATUS.md); with 0.2.2 the 87 suites pass under .NET and
   as WebAssembly GC, the module is 537 544 bytes and validates, and 119 (checkout), 123 (site) and 122 (Pages) checks pass in Chromium; CI green, merged to `main`. Not moved: the accounting grid (another session works there), the backend (it carries the compiler and the F# fork
   as submodules), and two of the repositories started on 2026-12-24 and 25 (teach, plan editor). The WebAssembly suites need the runner of this repository (`tests/Wasm/run.mjs`, `tests/HostInterop/host.mjs`): the
   applications' CI takes it by a sparse checkout of the release tag, and `bash build/test.sh wasm` by `FSHARP_WASM_DIR` (a checkout of this repository); a `fsharp-wasm test` command of the tool that carries
   its own runner would remove that and is not built.
3. **Done, 2026-12-26: the layers.** `fsharp-wasm-graphics` (the base library, GlyphAura and the compiler are packages and a tool; the golden test brings its font), `fsharp-wasm-gui` (core, graphics and Wasmecto are
   packages), the core (its tests take the package Wasmecto at a version of its own, `WasmectoVersion`) and the backend (core, graphics and runtime as packages, the glue from npm, four submodules that nothing read are
   gone) have no submodules. Measured against the released 0.2.1-preview packages from an empty cache: graphics builds in 37 s, its 17 test projects and 18 golden masters pass, and its three browser demos compile;
   the core's 473 tests pass; the backend's 82 + 101 tests pass, both modules validate and the canvas client passes 14 checks in Chromium. The GUI builds and passes 53 + 53 suites against the **latest** layers only:
   its Qr, Document and Review projects use projects of the core that the released 0.2.1-preview does not have, so its pinned leg is red until the layers are released again and `FwVersion` is raised.
4. Not yet on this model: Wasmecto and the runtime's libraries (they take the base library by a package at their own version, or by a checkout when `FSHARP_WASM_CORE_DIR` is set), the accounting grid (another
   session works there), the repositories started on 2026-12-24 and 25, and the compiler's own Dogfood suites, which still check out the sibling programs at fixed revisions.

**Logistic** moved on 2026-12-26 to 0.2.3-preview: 52 suites under .NET and as WebAssembly GC, 7 server and 13 browser checks against the latest layers, and on the released packages all but the web build: the published npm runtime 0.2.3-preview has no `tools/pwa.mjs` (on the runtime's `develop`, waits for its next release). It keeps three submodules of what is published nowhere: the shop's types (`Commerce.Domain`), the server layer (`FSharp.Wasm.Server`) and the edge host.

What a contributor does once this is done: `git clone` one repository, `dotnet tool restore`, `dotnet build`, `dotnet test`, `dotnet fsharp-wasm src/App --outDir dist`, `npm install`. No submodules, no environment variables.
