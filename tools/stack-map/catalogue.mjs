// The catalogue of the SDK: every library of the platform, where it lives, what it does and how big it is, read from the project files and the sources, not from what anyone remembers.
//   node tools/stack-map/catalogue.mjs [root=..] > docs/sdk-catalogue.md
//   node tools/stack-map/catalogue.mjs [root=..] --json > sdk.json        the same, as data (the page /sdk of the site reads it)
//
// `root` holds the checkouts of the repositories side by side.  A library is a project of a layer's repository that is packed (IsPackable) or, in the backend, one of the .NET reference libraries;
// what an application owns (its pages, its browser host, its tests) is not one.  The description is the project's <Description>, or else the first doc comment of its first file.  `apps` is
// the number of applications that build on it, from stack-map.mjs (where that tool knows the library; "–" where it does not).  The groups are the table GROUPS below: the one place that says
// what a library is for, so that a new library cannot appear without being put somewhere.
import { readdirSync, readFileSync, statSync, existsSync } from "node:fs";
import { basename, dirname, join, relative, resolve } from "node:path";
import { execFileSync } from "node:child_process";
import { fileURLToPath } from "node:url";

const args = process.argv.slice(2);
const json = args.includes("--json");
const root = resolve(args.find((a) => !a.startsWith("--")) ?? "..");
const here = dirname(fileURLToPath(import.meta.url));

// [group, what the group is for, matches]: the first group whose pattern matches the project name takes it
const GROUPS = [
  ["Language and host", "What a program compiled to WebAssembly GC stands on: the compiler, the base library and the glue to the browser", /^(FSharp\.Wasm\.Cli|WasmGc|FSharp\.Wasm\.Core|FSharp\.Wasm\.Interop|FSharpWasmRuntime(\.Store|\.Accounts)?)$/],
  ["Data layer", "Documents, tables, formulas and their history: one model under every application", /^FSharp\.Wasm\.(Data|Persist|Graph|Edit|Frame|Live|Formula|Registers|Info|Info\.Markdown|Markdown|Documents|Review)$/],
  ["Storage, accounts and API", "Where documents are kept, who may see them and how they cross the wire", /^FSharp\.Wasm\.(Store|Store\.Files|Accounts|Api|Auth|Contract|Protocol|Ghost|Host|Components|Dev|Observability|Reactive|Sdk|Server(\..+)?)$/],
  ["Processes and simulation", "Processes with supervisors, and simulation that replays: orchestration without threads", /^FSharp\.Wasm\.(Actors|Sim)$/],
  ["Look", "The look of the platform as data: tokens, icons, typed CSS and HTML", /^FSharp\.Wasm\.(Design|Icons|Ui)$/],
  ["Scene graph and rendering", "Geometry, the scene graph, picking, rendering and the hosts that draw it", /^(FSharp\.Math|GlyphAura|FSharp\.Graphics\.(Core|Primitives|Scene|SceneDsl|Render|Canvas|Interact|Tea|Icons|Host(\..+)?|Widgets))$/],
  ["Charts and diagrams", "Charts, graphs, maps and diagrams on the scene graph", /^FSharp\.Graphics\.(Plot|Plot\.Live|Charts|Charts\.Live|Figures|World|Diagrams)$/],
  ["Widgets and app shell", "The widgets of applications and the shell that hosts them", /^FSharp\.Gui(\..+)?$/],
  ["Tests", "Tests that run under .NET and as WebAssembly GC", /^Wasmecto$/],
  ["Domain libraries", "What one field needs: parts that are shared by the applications of that field", /^(FSharp\.Wasm\.(Payroll|Qr|Medical|Plc|Telemetry|Finance\..+)|Amano\.Tui)$/],
];
// the repositories that hold libraries of the platform, and the layer name for each
const REPOS = {
  "fsharp-wasm": "compiler", "fsharp-wasm-core": "core", "fsharp-glyph-aura": "glyph-aura", "fsharp-wasm-graphics": "graphics", "fsharp-wasm-gui": "gui", "fsharp-wasm-runtime": "runtime",
  "fsharp-wasmecto": "wasmecto", "fsharp-wasm-backend": "backend", "fsharp-wasm-medical": "medical", "fsharp-wasm-scada": "scada", "fsharp-wasm-finance-connectors": "finance-connectors", "amano.tui": "amano.tui",
};
const SKIP = new Set(["lib", "obj", "bin", "node_modules", "compiler", ".git", "dist", "vendor", "fable_modules", "core", "tests", "examples", "demo", "demos", "fable"]);
const NOT_LIBRARY = /Tests?$|WasmTests$|^Check$|Browser|Demo|Gallery|Shots|Runner|Scenes$|Plugin$|Generate$|^FSharp\.Wasm\.Scada\.(Mining|Hmi|ControlRoom|Mimic)/;

// the .NET reference libraries of the backend carry no <Description>, and the first doc comment of their files is an attribute's: said here, from the backend's README
const DESCRIBE = {
  "FSharp.Wasm.Protocol": "The GGBP patch format (Ghost-Graph Binary Patch): the wire of a document's edits between a server and its clients (.NET reference; FSharp.Wasm.Server is the portable one, byte for byte the same format).",
  "FSharp.Wasm.Ghost": "The shadow graph: what a client keeps of a server's document and applies the patches to (.NET reference).",
  "FSharp.Wasm.Reactive": "Signals and computed values for a backend module (.NET reference).",
  "FSharp.Wasm.Components": "The components of a backend module: key-value store, durable state, queue, storage and model-of-language calls (.NET reference).",
  "FSharp.Wasm.Auth": "Capabilities and roles on the functions of a backend module, and the guard that enforces them (.NET reference). To be merged with the fsharp-wasm-auth repository.",
  "FSharp.Wasm.Contract": "Contracts as attributed unions from which REST, GraphQL, gRPC and TypeScript are generated (.NET reference). FSharp.Wasm.Api of the core describes an API as values for both ways.",
  "FSharp.Wasm.Observability": "Metrics, traces and logs of a backend module (.NET reference).",
  "FSharp.Wasm.Host": "The host's side of a backend module: HTTP methods, requests, the imports a module is given (.NET reference).",
  "FSharp.Wasm.Dev": "The development loop: file changes, rebuild and reload of a backend module (.NET reference).",
  "FSharp.Wasm.Sdk": "The build pipeline of a backend module: targets, WIT, project structure (.NET reference).",
};
const walk = (dir, out = []) => {
  for (const name of readdirSync(dir)) {
    if (SKIP.has(name)) continue;
    const path = join(dir, name);
    if (statSync(path).isDirectory()) walk(path, out); else if (name.endsWith(".fsproj")) out.push(path);
  }
  return out;
};
// a project is packed when it says so (IsPackable, or a PackageId), or when a Directory.Build.props above it, inside the repository, does and the project does not say no
const packs = (text, dir, repo) => {
  if (/<IsPackable>\s*false/i.test(text)) return false;
  if (/<IsPackable>\s*true/i.test(text) || /<PackageId>/.test(text)) return true;
  for (let d = dir; d.startsWith(repo); d = dirname(d)) { const f = join(d, "Directory.Build.props"); if (existsSync(f) && /<IsPackable>\s*true/i.test(readFileSync(f, "utf8"))) return true; }
  return false;
};
const size = (dir) => {
  let lines = 0, files = 0;
  const go = (d) => { for (const n of readdirSync(d)) { if (["obj", "bin", "node_modules"].includes(n)) continue; const p = join(d, n); if (statSync(p).isDirectory()) go(p); else if (n.endsWith(".fs")) { files++; lines += readFileSync(p, "utf8").split("\n").length; } } };
  go(dir);
  return { files, lines };
};
const firstDoc = (dir, text) => {
  const file = (text.match(/<Compile Include="([^"]+)"/) ?? [])[1];
  if (!file || !existsSync(join(dir, file))) return "";
  const doc = readFileSync(join(dir, file), "utf8").split("\n").map((l) => l.trim()).filter((l) => l.startsWith("///")).map((l) => l.replace(/^\/\/\/\s?/, "").replace(/<\/?summary>/g, "").trim()).filter(Boolean);
  return doc.slice(0, 2).join(" ");
};
const clean = (s) => s.replace(/\s+/g, " ").trim().replace(/ Runs under \.NET and as WebAssembly GC\.$/, "");

// the number of applications that build on each library
const consumers = new Map();
try {
  const map = JSON.parse(execFileSync("node", [join(here, "stack-map.mjs"), root, "--json"], { encoding: "utf8", maxBuffer: 1 << 26 }));
  for (const l of map.libraries) consumers.set(l.name, l.apps);
} catch { /* the catalogue is still true without the counts */ }

const libs = [];
for (const [repo, layer] of Object.entries(REPOS)) {
  const dir = join(root, repo);
  if (!existsSync(join(dir, ".git"))) continue;
  for (const file of walk(dir)) {
    const name = basename(file, ".fsproj"), text = readFileSync(file, "utf8"), d = dirname(file);
    const packed = packs(text, d, dir);
    if (NOT_LIBRARY.test(name) || (!packed && layer !== "backend")) continue;
    const group = GROUPS.find(([, , re]) => re.test(name));
    libs.push({
      name, layer, repo, path: relative(dir, file), packed, group: group?.[0] ?? "Unplaced",
      does: DESCRIBE[name] ?? (clean((text.match(/<Description>([^<]*)/) ?? [])[1] ?? "") || clean(firstDoc(d, text))),
      ...size(d), apps: consumers.has(name) ? consumers.get(name) : null,
      uses: [...new Set([...text.matchAll(/<ProjectReference Include="([^"]+)"/g)].map((m) => basename(m[1].replace(/\\/g, "/"), ".fsproj")))].sort(),
    });
  }
}
// the compiler is one library of the platform, its parts are not
const keep = libs.filter((l) => !(l.layer === "compiler" && l.name !== "WasmGc" && l.name !== "FSharp.Wasm.Cli"));
const order = GROUPS.map(([g]) => g).concat("Unplaced");
keep.sort((a, b) => order.indexOf(a.group) - order.indexOf(b.group) || a.layer.localeCompare(b.layer) || a.name.localeCompare(b.name));
const date = new Date().toISOString().slice(0, 10);

if (json) {
  console.log(JSON.stringify({ generatedOn: date, groups: GROUPS.map(([name, about]) => ({ name, about })), libraries: keep }, null, 1));
  process.exit(0);
}
const out = [`# The SDK catalogue`, ``,
  `Generated by \`tools/stack-map/catalogue.mjs\` from the project files and the sources of the checkouts (${date}); do not edit.  A library is a project that is packed, or one of the .NET reference libraries of the backend.`,
  `\`apps\` is the number of applications that build on it (\`–\`: the stack map does not know the library); \`lines\` is F# source, tests excluded.  What should move or merge is in \`docs/sdk-reorg.md\`.`, ``];
for (const [group, about] of GROUPS.concat([["Unplaced", "A library that no group of the script names: put it in one", /$^/]])) {
  const rows = keep.filter((l) => l.group === group);
  if (!rows.length) continue;
  out.push(`## ${group}`, ``, `${about}.`, ``, `| library | repository | packed | lines | apps | what it does |`, `|---|---|---|---|---|---|`,
    ...rows.map((l) => `| \`${l.name}\` | ${l.repo} | ${l.packed ? "yes" : "no"} | ${l.lines} | ${l.apps ?? "–"} | ${l.does.replace(/\|/g, "/") || "(no description)"} |`), ``);
}
out.push(`${keep.length} libraries, ${keep.reduce((n, l) => n + l.lines, 0)} lines of F#.`);
console.log(out.join("\n"));
