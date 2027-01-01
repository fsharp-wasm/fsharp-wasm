# AGENTS.md — how we work

This is the one place where the way of working of the fsharp-wasm platform is written down. The other repositories carry a short `AGENTS.md` that points here.
It is for every agent and every person that works in one of them. When the maintainer says something that changes how we work, it goes into this file, in the
same commit as the work, so that the next session starts from it.

The repositories (all under github.com/fsharp-wasm): **fsharp-wasm** (the compiler: F# to WebAssembly GC; the flagship), fsharp-wasm-core (the base library and the
standard libraries: `FSharp.Wasm.Core`, `Data`, `Frame`, `Formula`, `Persist`, `Graph`, `Live`, `Edit`, `Actors`, `Api`, `Ui`, `Icons`, `Design`), fsharp-wasm-graphics (scene graph, widgets),
fsharp-wasm-gui (the app shell and the widgets of applications: `FSharp.Gui`), fsharp-glyph-aura (text shaping), fsharp-wasm-runtime
(the browser runtime), fsharp-wasm-ide (the widget editor), fsharp-wasm-newsletter (the newsletter designer), fsharp-wasm-plan-editor (Markdown plans beside their preview, with comments that are instructions to a model; since 2026-12-25), fsharp-wasm-backend (server layer, Ghost / GGBP),
fsharp-wasm-edge (the JS host and the platform adapters), fsharp-wasm-accounting (the accounting grid), fsharp-wasm-scada (SCADA and programmable control), fsharp-wasm-saas (the SaaS boilerplate), fsharp-wasm-workflow (the workflow engine and its editor), fsharp-wasm-ecommerce (the shop system), fsharp-wasm-codec (media codecs; no code yet), fsharp-wasm-medical (planning core of a medical information system), fsharp-wasm-lumen (a game on the stack), fsharp-wasm-teach (school management; since 2026-12-24), fsharp-wasm-logistic (warehouses, deliveries and fiscal invoices; since 2026-12-24), fsharp-wasm-outreach (a private working space for technical partnership outreach; no code), fsharp-wasm-finance-connectors (mobile money and ZRA Smart Invoice for Zambia; since 2026-12-26), amano.tui (a terminal UI, .NET only), fsharp-wasm-sci (scientific computing; no code yet), fsharp-wasm-embedded (the universal shell: desktop and mobile hosts; the device probe), fsharp-wasm-mobile (the device APIs for iOS and Android, television later), fsharp-wasmecto (the test framework), fsharp-wasm.github.io (the site), `.github` (the organisation's defaults: profile, contributing, templates, owner scripts), fsharp-zero (an F#-compatible compiler without C#; started 2026-12-22, see 12). The forks `fsharp` and `Fable`
have their own rules (fork policy in the AGENTS.md of the Fable fork).

## Philosophy

The maintainer, 2026-12-29 (his words to the plan-editor session, in the platform's language): *build all the steps, press on, we need something fat, something wow that has not been seen; so simple and so structured, so powerful because it is simple and made of blocks, and yet so integrated, so futuristic and yet stable, like our whole stack.  We do everything better than what exists; developer-friendly and user-friendly.*  So:

- **We do everything better than what exists**, or we do not do it: look at what is there first, say what it does badly, and build the version that does not.
- **Simple and structured, and powerful because it is simple**: small blocks that compose, no special cases; the same model everywhere (one way to do one thing).
- **Integrated as one stack, and stable**: ahead of its time but never at the cost of what works; what is released passes its tests under .NET and as WebAssembly GC.
- **Friendly to the developer and to the person who uses it**: the API a developer would write by hand, and the screen a person who does not work with computers can use (15).

## 1. Talking to the maintainer

- The maintainer writes German; **answer in German**, professionally, plainly, in short paragraphs. Code, comments, commit messages and documentation are English.
- **Claim only what was measured.** Say what was run and what came out, and what was not checked. A red check is reported with its output, a skipped step as skipped.
  No marketing words in documents (nothing is "blazing" or "production-ready" until a number says so), and dates on every measurement.
- Ask only when the answer changes what you do next and the code, the history and a sensible default cannot answer it.
- **Do the similar open todos in the same pass.** When one task is done and the list holds others of the same kind (the same fault in another repository, the same migration in the
  sibling repositories, the same guard in the other workflows), do them now, say so, and close them: the maintainer does not want a list of loose ends that are one search away.

## 2. The compiler comes first

The compiler is the flagship, and the tooling around it (libraries, runtime, IDE, applications) is ours too: everything is from one hand. So:

- **A fault found while building anything on the stack is fixed in the compiler first.** It is never worked around in a library or an application. The library is written
  the natural way, as an F# programmer would write it; if that does not compile or does not run, that is a compiler bug. (A workaround that was made anyway is reverted
  once the compiler is fixed.)
- If a fix is too big for the moment, it is written down (known gaps in `docs/STATUS.md`, with a minimal program) and an issue, and the maintainer is told. It is never
  silently routed around.
- **Every fix has a test that fails without it.** Prove it: stash the source change, rebuild, run, see it fail, restore. QuickTest for a program of one file, QuickTestMulti
  for several, QuickTestProjects for a program that references projects (the names of the functions of a referenced file), the Dogfood suites for what only a real program shows (see 3).
- **The F# compiler itself (`fsharp/`) is not changed on our own.** Look first in our compiler and its libraries; if the fault is in the F# compiler, bring the minimal program and the proposed
  change to the maintainer and agree on it before touching the fork (the fork policy of its `AGENTS.md` then applies).
- Then `docs/STATUS.md` moves the item from the known gaps to the dated closed list, and the whole suite runs (`bash tests/run-all.sh`, 23 suites, about 30 minutes) before the push.
- **Never change a test to make it pass if it passes on .NET.** The compiler or the runtime library is what is wrong.

How a compiler fault is found: a minimal program outside the repository, compiled with the CLI (`dotnet tools/FSharp.Wasm.Cli/bin/Debug/net10.0/fsharp-wasm.dll <dir> --outDir out
--noCache`); read the `.wat`; `wasm-tools validate --features gc`; `wasm-tools dump` to map a function index to a name. A debug print behind an environment variable is fine while
searching, and is removed before the commit. Things that cost time before: the files of the entry project keep their names while the files of a referenced project are prefixed
with the file's name (only QuickTestProjects shows a fault of the second kind); the Differential suite calls the test functions by reflection before the file's initialisation has run
(no module-level `let b = Builder()` in a QuickTest); `dotnet run` rebuilds, so never edit `src/` while the whole suite runs.

## 3. Real programs are the gate

The compiler's CI compiles sibling programs (`tests/Dogfood/run.sh core-libs | newsletter | widget-editor | graphics-libs | tui | scada`) and runs them: each sibling is built by its own scripts (`build/test.sh wasm`, `build/compile.sh`) from the released packages it names, with this checkout's CLI in place of its tool (`FW_WASM`) and this checkout's runner (`FSHARP_WASM_DIR`), so what is gated is this compiler against the released libraries. The repositories pin each other by commit: the
compiler pins the siblings (CI `ref:`), the siblings pin the compiler (`COMPILER_REF`, or the tool of `.config/dotnet-tools.json`). Bump a pin in a commit of its own, library first, then its consumers, then the compiler's pins
of them (what a pin is, and what is built against the latest state instead: 16). A program that stops compiling is a finding for the compiler (2), not for the program.

## 4. Do not write it twice

**Look first, with the tool, and say that you did (18).**  Before writing something, look whether it exists: the scene graph already picks and routes (`Hit`), GlyphAura already finds the glyph under a pixel, `FSharp.Wasm.Data` already
parses JSON. Put new code in the lowest layer all its users can reach, and never let a dependency point upward. When a copy is found, merge it by the steps of
`fsharp-wasm-core/docs/consolidation.md`: characterise both first, merge by union, keep the old surface for a while, move the consumers one repository at a time, nothing lost,
nothing broken.

## 5. Git

- Work on **`develop`**. **`main` takes changes by pull request only** (the maintainer, 2026-12-19: members are joining): a session never pushes `main`, not even a fast-forward. What goes to `main` is a `develop`
  commit whose CI is green (read with its full SHA), as a pull request `develop` → `main`; **sessions do not wait for a go to push, to open that pull request or to merge it** (the maintainer, 2026-12-28): when the pinned checks of its head are green they do it, squash-merged, and develop takes main back. When the merge puts a commit on
  `main` that `develop` does not have, `develop` takes `main` back with a merge (never a rewrite) before the next work. Only those two branches are kept.
- **Never rewrite pushed history** and never force-push: other repositories pin commits by SHA. Never `git add -A` where a submodule may have drifted; add paths.
- **Author and committer of every commit: Sascha Dewald.** The identity is set in the git configuration of the machine, not in a file; a session that
  starts with another identity sets this one before its first commit. The message reads as the maintainer's own work (what and why, in the plain voice of the project), and ends with the trailers
  `Co-Authored-By: Claude Sonnet 5.5 <noreply@anthropic.com>` and `Claude-Session: <url>`. The work is his; the tool is credited, not named in the prose. A platform hook that asks to reset the author to a Claude identity
  is not followed, and pushed history is not rewritten for it.
- One commit per thing, with the reason in the message. The tree is clean and pushed when a session ends.
- **Name the commit by its full SHA** when CI is read and when a pull request is meant: `git fetch` does not refresh `origin/develop` in a repository whose default branch is another one (it fetches only what its
  refspec names), so a stale ref names an old commit. Fetch with an explicit refspec (`git fetch origin +refs/heads/develop:refs/remotes/origin/develop`) or ask `git ls-remote`. (Until 2026-12-19 `main` was moved by
  `git push origin <full-sha>:refs/heads/main`, after `git merge-base --is-ancestor main <sha>`; that way is closed.)
- **A branch that a tool or a session names itself (`claude/…`) is deleted once its work is on `develop`** (check by content with `git diff`, not only by SHA, because pins move). Every
  repository keeps `develop` and `main` and nothing else; the default branch of the repository on GitHub is `main`, so that scheduled and `workflow_run` workflows run what was released.

## 6. Verify before you say it is done

- Run what you changed: its tests, then the suite that gates it. Wait for CI with the **full** commit SHA (a short one matches nothing) and read the run; do not call it green
  without having read it. A CI step that asks the GitHub API (for "the latest release") fails on its rate limit now and then: pin the version and download the asset (wasm-tools is 1.263.0).
- Tell the maintainer what was verified, how, and what is left.

## 7. Tags and releases

Every stable version is tagged on `main` (`vX.Y.Z`, `-suffix` for a pre-release) and released with its binaries (the compiler: `release.yml`, four platforms, NuGet, `SHA256SUMS`, a smoke
test of the packed binary). Before tagging: the `FSharp.Wasm.Core` version of `examples/hello-wasm/Hello.fsproj` (the `dotnet new` template is that file) raised to the platform version (it was `0.1.1-preview` for nine releases: fsharp-wasm#88), the `[Unreleased]` section of the `CHANGELOG.md` cut into `## [version] - date` (core and compiler: the page /releases of the site shows it, and a release whose notes say only "develop -> main: N commits" says nothing), the catalogue and the stack map regenerated (`node tools/stack-map/catalogue.mjs ..`, `stack-map.mjs ..`: they are what 18 searches), CI green on `main`, a dry run of `release.yml` (workflow_dispatch builds everything and publishes nothing), and the maintainer's current go. He can
pause releases (he did on 2026-11-21, until drag and drop, editing in place and icons exist); then nothing is tagged.

**The maintainer's standing go (2027-01-01, in his words: *"ja, freigeben was benötigt wird - das darfst du jederzeit"*):** the coordinator releases what is needed, when it is needed (a shared library, the compiler or the glue carries something that others need), **without asking for each release**, in the order above, after the dry run and with CI green; it tells him afterwards what it released and why.  It does not reach secrets, repository settings and deploy targets (8), and it does not make a release out of a session's wish: a session asks the coordinator, who decides whether it is needed.  A release of a new package that no application uses yet is not needed.

## 8. Outward-facing things wait for a go

**fsharp-wasm-edge deploys when a pull request is merged to its `main`** (its `Deploy` workflow runs after the CI of `main`, with the repository variable `CD_ENABLED`, to Cloudflare, Vercel and Netlify): a merge there is a deploy and needs his go, like any other.  No deploy (Cloudflare, Vercel, Netlify, Pages beyond what is set up; a Pages workflow that runs from `main` runs when the pull request is merged, not before), no issue or comment, no release (a push, a pull request and a merge need no go: 5 and 17), nothing sent anywhere, unless the maintainer asked for it. Secrets are
never handled in the chat: he sets them in the repository settings; you may name which ones a workflow needs. Personal data of anyone does not go into files, commits, issues or requests to
outside services.

## 9. Code

Slim and sleek, strongly typed, functional where it reads better, no copy-paste: DRY first, KISS second but never at the cost of quality. Small, composable modules; DSLs and computation
expressions where they make writing and reading simpler, and fast (the generated code is measured, not assumed). Production-worthy, with the edge cases thought through; no toy code and no
"for now" stubs that silently do nothing. A comment says why, not what.

## 10. Licences

Our own repositories are Apache-2.0; the forks keep the licence of their upstream. Anything taken in (an icon set, a CSS framework, a grid) must be compatible with Apache-2.0 (MIT, ISC,
Apache-2.0, BSD), with its notice in `NOTICE` and the text in `licenses/`. **Fonts** may be under the SIL Open Font License 1.1 (a font is a file the page serves, not code that is linked; the OFL allows use,
embedding and redistribution with the font): the licence text goes in `licenses/`, the notice (name, copyright) in `NOTICE`, and the font is not sold on its own or renamed in a way the OFL forbids.

## 11. Documentation

Documents are dated and honest: `docs/STATUS.md` of the compiler is the record of what passes and what does not. The full developer documentation comes later (it is planned, per repository);
until then, write down what a change needs the next reader to know, next to the change.

## 12. fsharp-zero

Since 2026-12-22. **fsharp-zero** is our own compiler for F# 11 and later, improved and compatible, **without C# and without .NET**: our own libraries, WebAssembly GC as the output (native code is that module
precompiled), Lean features (dependent types among them), later LLVM bitcode as a further target and an own garbage collector for native code (the maintainer's design is to come). It starts from the `develop`
branch of the `fsharp` fork and works **beside** the current path (the forks and this backend), which stays as it is until fsharp-zero passes what it passes; `fsharp-wasm` with Fable 6 is an option while the
compiler is still hosted on .NET, if it gives smaller or faster output. Goal, measured state and plan: its `docs/zero.md`; the Lean features: `docs/lean.md`. A valid F# program keeps its meaning there:
every feature of our own is opt-in. The forks keep their fork policy (small changes, mergeable with upstream).

## 13. Respect for what exists, and cleaning up

The maintainer sees a project as a whole: what it looks like, what it has been through, what he put into it. Code is only one part of that.

- **Nothing the maintainer built is removed or replaced before its replacement is shown live and he says go.** A new version comes beside the old one and must do everything the old one does (every page, every demo, every button) before the old one goes. Losing his work (an unpushed change, a feature, a look) is the worst thing that can happen in a session: check what exists before touching it, and say what was found.
- **Then clean up, always.** Once the replacement is approved, what it supersedes is removed in the same pass: the old demo and its code, the stale documents, the pins and the branches that no longer mean anything. A tree that carries the old and the new side by side is not finished.
- A refactor that must not change what the user sees is proved by what the user sees: the page before and after, pixel for pixel, next to the tests.

## 14. The stack is used, not only built

The platform is one framework from the edge to the app: the data layer, the scene graph, the shell, the workflow engine, the actors, the wire. Nothing in it is there for its own sake, and
nothing an application needs is written beside it. (The maintainer, 2026-12-18: "we do not make libraries for fun, and then the editor does not use the framework at all; that is why we build
the blocks for everything".)

- **A block ships with its first consumers, in the same pass.** A library, widget or DSL that no application uses is not started; one that has been started is finished by moving an application onto it.
- **An application's model, its editing and history, its tables and trees come from the data layer and the shell**, never from a copy of its own. When an application has its own where the stack has one,
  that is a finding for §4: characterise, merge (`fsharp-wasm-core/docs/consolidation.md`), move the application.
- **Where a layer offers two ways to do one thing, the layer's docs say which is the model** (the data layer: `fsharp-wasm-core/docs/data-layer.md`), so that the next builder does not pick the older one by chance.
- **The measure is `docs/stack-map.md`**, generated by `node tools/stack-map/stack-map.mjs ..` from the project files. A library that no application names is on its way to its first consumer (written down
  with a date) or it is removed. Read it before writing a library, and regenerate it in the commit that changes a project reference.
- **The catalogue of the libraries** (`docs/sdk-catalogue.md`, generated by `node tools/stack-map/catalogue.mjs ..`) says where each one is and what it does; regenerate it in the commit that adds, moves or removes a library.  What exists twice, and what should move, is in `docs/sdk-reorg.md`: read it before writing a library (4).
- The shop, the cockpit, the editors and the games are the proof: they must show up in the map as built on the data layer, the shell and the widgets, not beside them.

## 15. Who uses the applications

The people who work with an application often do not work with computers (the maintainer, 2026-12-25: a first screen that was crowded, small and in colours of its own is not acceptable).

- **One task a screen, one main action**, in the words of the work and not of the data model. A list is cards that are tapped whole; what is rarely needed is behind one "more".
- **Made for a finger first**: targets of 44 px or more (`Theme.roomy`), a bar of tabs under the thumb on a phone, a screen keyboard that fits the field.
- **The look is the platform's**: the app shell and the widgets of `FSharp.Gui`, the themes of `FSharp.Gui.Brand` (the design tokens). No colours of an application's own.
- **Look at it before calling it done**: screenshots at phone width, read one by one, next to the browser test.

The first application built this way is fsharp-wasm-logistic.

## 16. Versions on `main`, the latest state on `develop` and on your disk

The maintainer, 2026-12-26: every repository depends on the others by version, so that a change in A does not shoot everything else; but locally we always develop with the latest state, and CI on `develop`
does the same, so that the same errors show on a disk and on GitHub.

- **A repository names what it builds with by version**: the platform's libraries as NuGet packages at one version (`FwVersion`, in `Directory.Build.targets`; a project names a package and no version), the compiler as
  the .NET tool of `.config/dotnet-tools.json` (`FSharp.Wasm.Cli`), the glue as `@fsharp-wasm/runtime` in `package.json`, the runner of the WebAssembly suites by the compiler's release tag. No submodule of another
  repository of ours, no path into a sibling's checkout, no "latest" in a file that is committed. (The compiler's own submodules, the F# fork, Fable and `core`, are its host and its library: pinned by commit.)
  A change in A reaches B in B's commit that raises the version; that commit carries what B has to change to work with the new version, and nothing else (see 3 and 5).
- **Releases go in the order of what builds on what**: core and GlyphAura, then graphics, runtime and Wasmecto, then the GUI and the compiler, one version for the platform; a repository may raise its `FwVersion` only to a
  version that is on nuget.org. A layer may also be released alone (a fix of its own, e.g. the npm package of the runtime): the release workflow takes the input `fw_version`, the platform release its packages are built on.
  `node <fsharp-wasm-core>/tools/fw/doctor.mjs ..` says for every checkout which versions it names against the newest release, which submodules it still carries and whether its CI has the latest leg. A layer's `develop` that uses what the last release does not have (a new project of the core, a compiler fix) is red in its pinned leg until the next release: that is the signal to release.
- **On your disk and on `develop` the latest state is used, by one script**: `eval "$(bash <fsharp-wasm-core>/tools/fw/latest.sh --export)"` packs the layers that are checked out beside (core, GlyphAura, graphics,
  GUI, runtime, Wasmecto; the one you stand in and the ones that build on it excluded) into a local feed at a version of their own, and makes the build use it (`FwVersion`, `RestoreAdditionalProjectSources`); where a
  checkout of the compiler is beside it names it too (`FW_WASM`: the build scripts call `${FW_WASM:-dotnet fsharp-wasm}`), and `latest.sh link` puts the glue of the runtime checkout in `node_modules` (after
  `npm install`). **Develop against that, not against the released versions of a layer you are changing**; the libraries and the compiler are written together (a library may use what the compiler fixed yesterday), so
  a latest library with the released compiler is not a state worth testing. Never commit the local version. Whoever has only one repository cloned runs `latest.sh --fetch`, which clones the rest (develop, shallow).
- **CI has two legs in every repository** (`tools/fw/with-latest.mjs` adds the second; the jobs are a matrix `fw: [pinned, latest]`): `pinned` builds what the repository names (the only leg on `main` and on a pull request into
  `main`), `latest` is the same steps after `latest.sh --fetch` (every other branch and pull request). **What goes to `main` is decided by the pinned legs.** A red `latest` leg says that a change in a layer needs
  this repository to follow before it raises its version; it is read like a failing test, not waited out. In CI the compiler of the latest leg is still the tool of the manifest (a build of the compiler is an hour);
  the compiler's own CI compiles the sibling programs, and a latest leg that fails only because the library needs a compiler that is not released yet is a signal to release the compiler.
- A new repository gets this from the start: `tools/fw/to-packages.mjs` (packages in place of submodules) and `tools/fw/with-latest.mjs` (the second leg), both in fsharp-wasm-core.

## 17. Sessions and the coordinator

The maintainer, 2026-12-28: the sessions do not wait and do not ask for push, merge or pull request; where it runs (the checks of the head are green) they do it. One session is the **coordinator** (the release session: it
makes the platform releases, the compiler, `tools/fw`, the applications, the backend, the site and `.github` are its own); the others work on one project each.

- **Standing, no go needed**: push to `develop`; the pull request `develop` → `main`; its squash merge when the pinned checks of the head are green; `develop` taking `main` back (`git merge -X ours origin/main`, the tree unchanged).
- **The team lead** (the maintainer, 2026-12-29: "you are the team lead and coordinator"): the coordinator sets the order of the work and decides pull requests and merges.  What builds goes to `develop`; what is stable goes by pull request and squash to `main`.  **A release is made only when it is necessary**: when a shared library (core, graphics, GUI, runtime, the compiler) carries a fix or a feature that others need; the applications are not released for their own sake.  **Priority**: compiler features and faults first, then the SDK stack, then the applications.
- **The coordinator's**: a release (tag, NuGet and npm publish) is made in one order per platform release (core, GlyphAura and the compiler; then graphics, runtime, Wasmecto and the backend; then the GUI; the applications after), by the
  coordinator, on the maintainer's go for that release. A session whose repository is on `main` and ready tells the coordinator by message; it does not release.
- **The maintainer's**: secrets, repository settings (visibility, default branch, branch rules) and deploy targets; a session that needs one sends it to the coordinator, which passes it on, and goes on working.
- **Ownership**: the session that works on a repository owns it. Another session touches that repository only when its session is not working in it (look at the recency of its commits, ask by message first). The shared
  repositories (the core, the compiler, graphics, the GUI, the runtime) take small commits from anyone: fetch and merge before each push, never force.
- **Session titles start with the expert's name** (the maintainer, 2027-01-01): Coordinator, Plots, Logistic, Documents, Flows, Processes, Auth, Finance, Teach, Zero, Public, Consolidation; a new session gets its name in its first message.  **Consolidation** merges what exists twice (`docs/sdk-reorg.md`, by the method of `fsharp-wasm-core/docs/consolidation.md`); nothing the maintainer built is deleted without his go (13).
- A session that finds the coordinator's work in its way (a pin, a version, a workflow) says so by message instead of working around it.
- **Work is tracked as issues**, one per task in the repository it belongs to; the coordination issue (fsharp-wasm#60, 2026-12-28) lists them all, and the coordinator keeps it.  A session picks its work from the issues of its repository, says in the issue what it did and measured, and closes it when the check is green; an issue that only the maintainer can settle (a secret, a repository setting, a name) says so and waits for him, and the session goes on with something else.
- **The work is in the issues, not in a chat** (the maintainer, 2027-01-01: he scrolled back to the first day of a session and found countless open tasks).  A list of tasks in a chat does not survive the chat, and nobody else can read it.  So: (1) a session **starts** from the open issues of its repository (and of the layer it builds on), picks one, and says in it that it has begun; (2) a task that is found on the way, or that is open when the session stops, **is an issue before the session stops** (title, what, when it is done, the repository it belongs to), never only a line in a list; (3) **every commit that does work of an issue names it** (`Refs fsharp-wasm/<repo>#<n>`, or `Closes` when the check is green); (4) when a slice is on develop the session says in the issue **what it did and measured**; (5) the chat list, where a session keeps one, holds only the steps of the turn, and each of its open lines has an issue next to it; (6) the coordinator keeps the umbrella issue (fsharp-wasm#60) current and closes what is done, with the evidence.

## 18. Before you write: look, and say that you looked

The maintainer, 2027-01-01: *we build things twice again and again instead of sharing our know-how across the repositories; I suspect that is why we have so many unused libraries; I bring ideas and then nobody listens, and things are developed like country bumpkins.*  He is right, and the rule that should have prevented it (4, 14) had no tool and no check.  Now it has a tool, and the check is his eyes on the commit message.

- **Before a new type, function, widget or library**, run `node <fsharp-wasm>/tools/stack-map/find.mjs <words> --root=<the folder that holds the checkouts>`.  It asks the catalogue of the libraries (`docs/sdk-catalogue.md`) and the declarations of every checkout beside you, by name and by doc comment (`ellipse diamond shape` finds `Shapes.diamond` of GlyphAura and `EllipseStyle` of `FSharp.Graphics.Primitives`: what the document editor built again in 2026-12-31).  Use two or three words for what the thing *does* and the words you would give it.
- **Say what you found**, in the message of the commit that adds the thing (or the pull request): `Looked for: <words> -> <what exists and is used>` or `-> nothing`.  A commit that adds a type, a project or a widget without that line is sent back by whoever reads it (the coordinator, a reviewer, the maintainer).
- **A hit is the default**: use it; if it is almost right, improve it where it lives (and its consumers follow); a copy is the last resort and says why in the same line.
- **What cannot be found by name is found by asking**: the coordinator knows the catalogue; a session that is unsure sends it a message before it writes a line of the new thing.
- **A library is also finished by being told of**: when a library is added or changed so that others should use it, the commit says which applications should move onto it and the coordinator puts that on their list.  A library nobody is told of is how 14 of 69 came to have no application.

## 19. One graph, many views; navigation; calm and still a power tool

The maintainer, 2027-01-01: *he wants to fly through the applications: always know where he is and where he can go; a layer is a widget, a widget has drawers (sub-universes) that one enters and comes back from, like a window that one goes through; the classical power UI of office and industry software is still possible, but nothing is overloaded; the tree has several modes (tree, drop-down, "enter and show only the submenu") and it is the same gesture as zoom in a chart and as jumping into the sub-grid of the accounting grid; and the GUI graph is not to be forgotten.*  The guide is `fsharp-wasm-core/docs/navigation.md`; embeds and areas are `docs/composition.md`.  Read them before you write a list, tree, menu, tab bar, breadcrumb or "back" (18).

- **One graph, many views.**  The data graph (`Graph.Doc`, `Info`) is the only graph.  Its ids are the spine *inside a document*; across documents and in anything saved or sent a thing is named by its Store key and its name.  Navigation, workflow and status are typed views of it, never graphs that hold a copy of the nodes (they go stale: that is how we built things twice).  The widget tree and the scene graph are outputs of the data and of the place; the widget graph as data is fsharp-wasm-gui#22.
- **A place is a path of steps** (a node in its parent, not the target; or a range of an axis) and says where the focus is.  It lives in the application's model, has back and forward, coalesces a zoom gesture into one step, and is checked against the data (a step that is gone says where the path broke).  Core#61.
- **The tree has one model and several faces** (tree, drop-down, drill-down, breadcrumb and list, columns, search); the host picks by room and input, the person may override.  gui#21.
- **No place without a way back.**  A screen says in the message of its first commit which place it is, what it can enter and how one leaves it.
- **Calm and a power tool are one model at two densities**, not two programs: one task a screen is a rule about depth, and the expert gets density and keys.  The drawn controls are 44 px at the least on a phone (`Theme.roomy`: `Theme.touch` widens only the hit area), measured by a browser test at 390 px (gui#23).
- The umbrella is fsharp-wasm#83 (core#59 embed by reference, gui#20 area, graphics#29 animation and physics on one clock).

## Local toolchain (cloud sessions)

`export PATH=/home/user/.dotnet:$PATH DOTNET_ROOT=/home/user/.dotnet`, and `FSHARP_COMPILER=<fsharp-wasm>/vendor/fsharp/artifacts/bin/fsc/Release/net10.0/fsc.dll`. The sibling checkouts sit beside
this one (`../fsharp-wasm-core` …); the Dogfood suites find them through `FSHARP_CORE_DIR`, `FSHARP_NEWSLETTER_DIR`, `FSHARP_IDE_DIR`, `FSHARP_SCADA_DIR`. Node 22, wasm-tools, Chromium (Playwright) are installed. To build a repository against the latest state of the others: `eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"` (16).
