// The stack map: which application builds on which layer of the platform, read from the project files, not from what anyone remembers.
//   node tools/stack-map/stack-map.mjs [root=..] > docs/stack-map.md
//   node tools/stack-map/stack-map.mjs [root=..] --json > stack-map.json        the same, as data (the page of the site reads it)
//
// `root` holds the checkouts of the repositories side by side (a layer that has no checkout there is taken from the `lib/` of one that pins it).  The projects of the
// layers are the libraries (not their demos, tests and browser hosts); a project "names" another when its project file references it (as a project or as its package), and an application "builds on"
// a library when one of its projects reaches it, directly (●) or through another library (○).  The copies of a layer below `lib/` are not read as applications.
import { readdirSync, readFileSync, statSync, existsSync } from "node:fs";
import { basename, join, resolve } from "node:path";

const args = process.argv.slice(2);
const json = args.includes("--json");
const root = resolve(args.find((a) => !a.startsWith("--")) ?? "..");
const LAYERS = { // layer -> [repository, the folder it has under `lib/` of the repositories that pin it]
  core: ["fsharp-wasm-core", "fsharp-wasm-core"], graphics: ["fsharp-wasm-graphics", "graphics"], gui: ["fsharp-wasm-gui", "gui"], runtime: ["fsharp-wasm-runtime", "runtime"],
  workflow: ["fsharp-wasm-workflow", null], saas: ["fsharp-wasm-saas", null], backend: ["fsharp-wasm-backend", null],
};
const APPS = ["accounting", "saas", "scada", "workflow", "newsletter", "ide", "plan-editor", "backend", "lumen", "codec", "ecommerce", "sci", "teach", "logistic", "finance-connectors"];
// what is in a layer's repository but is not a library of it
const NOT_LIBRARY = /Tests?$|WasmTests$|^Check$|Browser|Demo|Gallery|Shots|Runner|Scenes$|Plugin$|^(ActorOrchestra|Bench|CanvasDraw|Mandelbrot|Counter|Dashboard|IndexedDbCrud|RealtimePubSub|Todo|WebComponent|WebGpuBasic|WebGpuDirect|WorkerActor|GhostTodo\w*|Design\.Generate|FSharp\.Wasm\.Dev|FSharp\.Wasm\.Interop)$/;
const SKIP = new Set(["lib", "obj", "bin", "node_modules", "compiler", ".git", "dist", "vendor", "fable_modules", "core", "tests", "examples"]);

const walk = (dir, out = []) => {
  for (const name of readdirSync(dir)) {
    if (SKIP.has(name)) continue;
    const path = join(dir, name);
    if (statSync(path).isDirectory()) walk(path, out);
    else if (/\.(fsproj|props)$/.test(name)) out.push(path);
  }
  return out;
};
const where = (layer) => {
  const [repo, sub] = LAYERS[layer];
  if (existsSync(join(root, repo, ".git"))) return join(root, repo);
  if (sub) for (const other of readdirSync(root)) if (existsSync(join(root, other, "lib", sub, ".git")) || existsSync(join(root, other, "lib", sub, "README.md"))) return join(root, other, "lib", sub);
  return null;
};
// a library is named as a project file or, where the platform is taken as packages, as the package of the same name
const REFERENCES = [/([\w.]+?)\.(?:fsproj|props)\b/g, /<PackageReference\s+Include="([\w.]+)"/g];
const named = (file) => { const text = readFileSync(file, "utf8"); return REFERENCES.flatMap((r) => [...text.matchAll(r)].map((m) => basename(m[1]))); };

// every project of every checkout, with the projects it names (two projects of one name in a repository, an old and a new one, are one entry that names what both name)
const graph = new Map(), home = new Map();            // project -> Set of names; project -> its repository/layer
const read = (dir, tag) => { for (const file of walk(dir)) if (file.endsWith(".fsproj")) { const p = basename(file, ".fsproj"); graph.set(`${tag}/${p}`, new Set([...(graph.get(`${tag}/${p}`) ?? []), ...named(file).filter((n) => n !== p)])); home.set(`${tag}/${p}`, tag); } };
const layerDir = Object.fromEntries(Object.keys(LAYERS).map((l) => [l, where(l)]));
for (const [layer, dir] of Object.entries(layerDir)) if (dir) read(dir, layer);
for (const app of APPS) { const dir = join(root, `fsharp-wasm-${app}`); if (existsSync(join(dir, ".git")) && !(app in LAYERS)) read(dir, app); }
for (const app of ["saas", "workflow", "backend"]) { const dir = layerDir[app]; if (dir) read(dir, app); }

const libraries = [...graph.keys()].filter((k) => k.split("/")[0] in LAYERS && !NOT_LIBRARY.test(k.split("/")[1]));
const byName = new Map(libraries.map((k) => [k.split("/")[1], k]));
// the libraries an application reaches: [direct, through]
const reach = (app) => {
  const direct = new Set(), seen = new Set();
  const visit = (k, first) => { for (const n of graph.get(k) ?? []) { const lib = byName.get(n); if (!lib || (lib.startsWith(`${app}/`) && first)) continue; if (first) direct.add(lib); if (!seen.has(lib)) { seen.add(lib); visit(lib, false); } } };
  for (const k of graph.keys()) if (k.startsWith(`${app}/`) && !/Tests?$|WasmTests$/.test(k)) visit(k, true);
  return { direct, through: new Set([...seen].filter((l) => !direct.has(l))) };
};
const apps = APPS.filter((a) => [...graph.keys()].some((k) => k.startsWith(`${a}/`)));
const reached = Object.fromEntries(apps.map((a) => [a, reach(a)]));
const mark = (a, lib) => (lib.startsWith(`${a}/`) ? "▪" : reached[a].direct.has(lib) ? "●" : reached[a].through.has(lib) ? "○" : "·");
const count = (lib) => apps.filter((a) => !lib.startsWith(`${a}/`) && (reached[a].direct.has(lib) || reached[a].through.has(lib))).length;

const idle = libraries.filter((l) => count(l) === 0);
if (json) {
  const own = (a) => [...graph.keys()].filter((k) => k.startsWith(`${a}/`) && !/Tests?$|WasmTests$/.test(k)).map((k) => k.split("/")[1]);
  console.log(JSON.stringify({
    generatedOn: new Date().toISOString().slice(0, 10), apps,
    libraries: libraries.map((l) => ({ layer: l.split("/")[0], name: l.split("/")[1], marks: Object.fromEntries(apps.map((a) => [a, mark(a, l)])), apps: count(l) })),
    idle: idle.map((l) => l.split("/")[1]),
    perApp: apps.map((a) => ({ app: a, direct: reached[a].direct.size, through: reached[a].through.size, own: own(a) })),
  }, null, 1));
  process.exit(0);
}
const out = [`# The stack map`, ``,
  `Generated by \`tools/stack-map/stack-map.mjs\` from the project files of the checkouts (${new Date().toISOString().slice(0, 10)}); do not edit.`,
  `\`●\` a project of the application references the library, \`○\` it reaches it through another library, \`▪\` it is the application's own, \`·\` no.`, ``,
  `| layer | library | ${apps.join(" | ")} | apps |`, `|---|---|${apps.map(() => "---").join("|")}|---|`,
  ...libraries.map((l) => `| ${l.split("/")[0]} | \`${l.split("/")[1]}\` | ${apps.map((a) => mark(a, l)).join(" | ")} | ${count(l)} |`), ``];
out.push(`## Libraries that no application builds on, not even through another library (${idle.length} of ${libraries.length})`, ``, ...idle.map((l) => `- ${l.split("/")[0]}: \`${l.split("/")[1]}\``), ``);
out.push(`## Each application: the libraries it builds on, and its own projects`, ``);
for (const a of apps) {
  const r = reached[a], own = [...graph.keys()].filter((k) => k.startsWith(`${a}/`) && !/Tests?$|WasmTests$/.test(k)).map((k) => k.split("/")[1]);
  out.push(`- **${a}**: ${r.direct.size} directly, ${r.through.size} through others; its own: ${own.map((p) => `\`${p}\``).join(", ") || "none"}`);
}
console.log(out.join("\n"));
