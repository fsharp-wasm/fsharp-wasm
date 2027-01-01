# The SDK, re-organised: findings and proposals

**2026-12-28.**  Written from the project files and the sources of the checkouts (`docs/sdk-catalogue.md` is the generated inventory: 82 libraries, about 90 000 lines of F#).  Everything here is **a proposal**: nothing is decided, and nothing the maintainer built is removed or replaced before its replacement is shown live and he says go (AGENTS.md, section 13).  Each proposal is an issue in the repository it concerns; the list of all open work is [https://github.com/fsharp-wasm/fsharp-wasm/issues/60](https://github.com/fsharp-wasm/fsharp-wasm/issues/60).

## 1. What the stack is

Nine groups, from the lowest layer up (the catalogue says which library is in which):

| group | repository | what it is for |
|---|---|---|
| Language and host | fsharp-wasm, fsharp-wasm-core, fsharp-wasm-runtime | the compiler, the base library, the glue to the browser |
| Data layer | fsharp-wasm-core | documents, tables, formulas, their history: `Data`, `Persist`, `Graph`, `Edit`, `Frame`, `Live`, `Formula`, `Registers`, `Info`, `Markdown`, `Documents`, `Review` |
| Storage, accounts and API | fsharp-wasm-core, fsharp-wasm-backend | `Store`, `Accounts`, `Api`; the portable `Server.*` and the .NET reference libraries |
| Processes and simulation | fsharp-wasm-core | `Actors`, `Sim` |
| Look | fsharp-wasm-core | `Design`, `Icons`, `Ui` |
| Scene graph and rendering | fsharp-wasm-graphics, fsharp-glyph-aura | `Math`, `Core`, `Primitives`, `Scene`, `SceneDsl`, `Render`, `Canvas`, `Interact`, `Tea`, the hosts, GlyphAura |
| Charts and diagrams | fsharp-wasm-graphics | `Plot`, `Charts`, `Figures`, `Diagrams`, `World` and two live bindings |
| Widgets and app shell | fsharp-wasm-gui | `FSharp.Gui` and one satellite per library it must not depend on (`Accounts`, `Brand`, `Charts`, `Document`, `Markdown`, `Qr`, `Review`) |
| Tests, domain libraries | fsharp-wasmecto, fsharp-wasm-scada, -finance-connectors, -medical, amano.tui | Wasmecto; `Plc`, `Telemetry`, the Zambian connectors, the planning core, a terminal UI |

The layering is clean where it was checked: the satellites of the GUI exist so that `FSharp.Gui` does not reference every core library; the core uses nothing of ours.  The problems are not in the layers but in **copies**: the same thing built twice in different places.

## 2. What exists twice (measured 2026-12-28), and what to do about it

Order by what it costs to leave it: first the ones that are the same code, then the ones that are the same idea.

| # | what | measured | proposal | issue |
|---|---|---|---|---|
| 1 | **Smart Invoice** in logistic and in finance-connectors | `Invoice.fs` (135 lines) and `Tax.fs` (66) identical, `Time.fs` 17 lines apart, `Vsdc.fs` diverged (166 / 255), `Classes.fs` only in logistic | **the code is one since 2027-01-01** (measured by the Finance session: `Classes`, `Invoice`, `Tax` identical, `Time` only civil, `Vsdc` of finance a superset); left: the release of the package (finance-connectors#6, the key is the maintainer's step) and two calls in logistic | [finance](https://github.com/fsharp-wasm/fsharp-wasm-finance-connectors/issues/1), [logistic](https://github.com/fsharp-wasm/fsharp-wasm-logistic/issues/3) |
| 2 | **Three Elmish loops**: `Graphics.Tea`, `Browser.Elmish`, `Gui.Host` | three `Program` types, two kinds of `Cmd` (a union that tests can read, a list of functions) | one `Program`, `Cmd`, `Sub` in the core; each target keeps only its renderer | [https://github.com/fsharp-wasm/fsharp-wasm-core/issues/32](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/32) |
| 3 | **Two histories**: `Edit.History` and `Graph.Timeline` | lists of operations vs undo of patches on a `Doc`; `Review` already uses the document; 11 applications build on `Edit` | `Edit` becomes a view of a `Doc`; the plan of the data layer | [https://github.com/fsharp-wasm/fsharp-wasm-core/issues/33](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/33) |
| 4 | **Two widget sets**: `Graphics.Widgets` and `FSharp.Gui` | 1390 vs 5030 lines; the last outside user of the old one is the backend's canvas demo | move the demo and the tests, then remove the old package — **the maintainer's go** | [https://github.com/fsharp-wasm/fsharp-wasm-graphics/issues/18](https://github.com/fsharp-wasm/fsharp-wasm-graphics/issues/18) |
| 5 | **Auth three times**: backend `Auth`, the new `fsharp-wasm-auth`, core `Accounts` | same package name twice (the maintainer told the Auth session to merge the two) | `Accounts` stays policy and sync; the merged `Auth` is providers and the capability guard; no package of that name until it is settled | [https://github.com/fsharp-wasm/fsharp-wasm-backend/issues/14](https://github.com/fsharp-wasm/fsharp-wasm-backend/issues/14) |
| 6 | **Two ways to describe an API**: backend `Contract` and core `Api` | `Contract` (1282 lines) has no application; `Api` is portable and served by `Server.Api` | `Api` is the model; generate from it or retire `Contract` — **the maintainer's decision** | [https://github.com/fsharp-wasm/fsharp-wasm-backend/issues/12](https://github.com/fsharp-wasm/fsharp-wasm-backend/issues/12) |
| 7 | **Reference libraries nobody builds on** | `Auth`, `Components`, `Contract`, `Ghost`, `Host`, `Observability`, `Protocol`, `Reactive`: 0 applications, about 6 300 lines | a first consumer with a date, or "reference, not packaged"; `Protocol` and `Ghost` are the oracle of the GGBP wire | [https://github.com/fsharp-wasm/fsharp-wasm-backend/issues/13](https://github.com/fsharp-wasm/fsharp-wasm-backend/issues/13) |
| 8 | **The charting family**: seven packages, two live bindings with no consumer | `Plot` 1923, `Charts` 1525, `Figures` 2005, `Diagrams` 370, `World` 20, `Charts.Live` 165, `Plot.Live` 124 | **done 2027-01-01**: `Plot.Live` is inside `Charts.Live`, the page is graphics `docs/which-chart.md` (graphics#19 closed); left: the consumer, `Forecast.Charts` | [https://github.com/fsharp-wasm/fsharp-wasm-graphics/issues/19](https://github.com/fsharp-wasm/fsharp-wasm-graphics/issues/19) |
| 9 | **Domain libraries in the lowest layer** | `Payroll` (Zambia law), `Registers`, `Accounts`, `Qr`, `Sim`: one application each | `Payroll` to the finance repository; the others stay until a second consumer shows otherwise | [https://github.com/fsharp-wasm/fsharp-wasm-core/issues/34](https://github.com/fsharp-wasm/fsharp-wasm-core/issues/34) |

Since 2027-01-01 a session **Consolidation** owns rows 2, 3, 4 and 9 and the widget graph (fsharp-wasm-gui#22); the experts own the others (Plots: 8, Auth: 5, Finance and Logistic: 1).  Characterisations: `fsharp-wasm-core/docs/elmish.md`.

Not proposed, on purpose: `Wasm.Icons` and `Graphics.Icons` (shapes and their drawing, not copies), `Info.Markdown` and `Markdown` (the first uses the second), `Gui.*` satellites (a rule, not a copy: a widget for library X lives in `Gui.X`), `Wasm.Ui` and the runtime's `Browser.Html` (a document tree that prints, and a builder of DOM nodes with events; they share a vocabulary of element names and could share it, but the gain is small and the two have different outputs).

Naming, to write down rather than change: *Graph* means the incremental data graph and document (`FSharp.Wasm.Graph`), *Network* nodes and edges as data (`Frame.Network`), *Figures* and *Diagrams* their drawing.

## 3. Where things should be

The rule of the platform (AGENTS.md, section 4) is: the lowest layer **all its users can reach**, and never a dependency that points upward.  Applied:

- A library with one user lives in that user's repository until a second one appears; it moves down then (and not before: `Payroll`, `Registers`, `Accounts`, `Sim`).
- Country law and provider connectors live together, in the finance repository (Smart Invoice, mobile money, payroll): they change with the authorities, not with the platform.
- What renders (scene, DOM, widgets) lives above what computes (the Elmish program, histories, documents); a loop that is copied three times belongs below the three.
- The portable server layer (`Server.*`, packed) and the .NET reference libraries (not packed) are one story told twice: say which is the model (the portable one) and keep the reference only where it is the oracle of a test.

## 4. Order of work

1. **Smart Invoice** (code that is the same; waits for the finance repository to be public and released).
2. **Live charts** in one package (owner: the plots session; small).
3. **The Elmish program** and **the history** (design first: characterise what each `Cmd` can say and what `History` folds).
4. **Auth**, **Contract and Api**, the backend's reference libraries (decisions of the maintainer).
5. **Widgets** retired, **Payroll** moved (each with its consumer, shown live).

The catalogue is regenerated by `node tools/stack-map/catalogue.mjs <checkouts> > docs/sdk-catalogue.md` and read by the page `/sdk` of the site; `docs/stack-map.md` says who builds on what.

Also open for the roll-out of versions (not copies): [https://github.com/fsharp-wasm/fsharp-wasm-teach/issues/7](https://github.com/fsharp-wasm/fsharp-wasm-teach/issues/7), [https://github.com/fsharp-wasm/fsharp-wasm/issues/50](https://github.com/fsharp-wasm/fsharp-wasm/issues/50), [https://github.com/fsharp-wasm/fsharp-wasm/issues/51](https://github.com/fsharp-wasm/fsharp-wasm/issues/51), the settings only the maintainer can change [https://github.com/fsharp-wasm/.github/issues/4](https://github.com/fsharp-wasm/.github/issues/4), and a stale line of `docs/STATUS.md` [https://github.com/fsharp-wasm/fsharp-wasm/issues/53](https://github.com/fsharp-wasm/fsharp-wasm/issues/53).
