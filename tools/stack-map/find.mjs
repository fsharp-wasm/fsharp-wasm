// "Did we build this already?"  Ask it before you write a type, a function or a library.
//   node tools/stack-map/find.mjs <word ...> [--root=..] [--max=20]
//
// It asks two things.  First the catalogue of the libraries (docs/sdk-catalogue.md): what each is for.  Then the sources of every checkout that lies beside this one (`root`): the types, modules and
// functions whose name, or whose doc comment, holds your words (a name is read by its words: `DiamondShape` is `diamond` and `shape`).  Most hits first.  Nothing found is an answer too: then write it,
// in the lowest layer all its users can reach, and say in the commit message what you looked for (`Looked for: ellipse diamond box shape -> nothing` or `-> FSharp.Graphics.Primitives`).
import { readdirSync, readFileSync, statSync, existsSync } from "node:fs";
import { basename, dirname, join, relative, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const args = process.argv.slice(2);
const flag = (name, dflt) => (args.find((a) => a.startsWith(`--${name}=`)) ?? `--${name}=${dflt}`).split("=")[1];
const root = resolve(flag("root", ".."));
const max = Number(flag("max", 20));
const words = args.filter((a) => !a.startsWith("--")).map((w) => w.toLowerCase());
if (words.length === 0) { console.error("usage: node tools/stack-map/find.mjs <word ...> [--root=..] [--max=20]"); process.exit(1); }

const here = dirname(fileURLToPath(import.meta.url));
const SKIP = new Set(["lib", "obj", "bin", "node_modules", ".git", "dist", "vendor", "fable_modules", "artifacts", "packages", "publish"]);
const split = (name) => name.replace(/([a-z0-9])([A-Z])/g, "$1 $2").replace(/_/g, " ").toLowerCase();
const has = (text, w) => text.includes(w) || text.includes(w.replace(/s$/, ""));

// ---- the catalogue -------------------------------------------------------------------------------------------------------------------------------------------------------------------
const catalogue = join(here, "..", "..", "docs", "sdk-catalogue.md");
const rows = existsSync(catalogue) ? readFileSync(catalogue, "utf8").split("\n").filter((l) => l.startsWith("| `")) : [];
const libs = rows
  .map((row) => {
    const cells = row.split("|").map((c) => c.trim());
    const text = row.toLowerCase();
    return { name: cells[1].replaceAll("`", ""), repo: cells[2], what: cells[cells.length - 2], score: words.filter((w) => has(text, w)).length };
  })
  .filter((l) => l.score > 0)
  .sort((a, b) => b.score - a.score)
  .slice(0, 8);
console.log(`Libraries (docs/sdk-catalogue.md, ${rows.length} of them) that say something about: ${words.join(" ")}`);
if (libs.length === 0) console.log("  none");
for (const l of libs) console.log(`  ${l.score}/${words.length}  ${l.name}  (${l.repo})  ${l.what.slice(0, 150)}`);

// ---- the sources ---------------------------------------------------------------------------------------------------------------------------------------------------------------------
const DECL = /^\s*(?:(?:private|internal|inline|static|abstract|override|default)\s+)*(type|module|and|let|member|val)\s+(?:(?:private|internal|inline|rec|mutable|this\.|_\.|x\.)\s*)*([A-Za-z_][\w']*)/;
const hits = [];
const walk = (dir, repo) => {
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (entry.isDirectory()) { if (!SKIP.has(entry.name)) walk(join(dir, entry.name), repo); continue; }
    if (!entry.name.endsWith(".fs")) continue;
    const file = join(dir, entry.name);
    if (statSync(file).size > 400_000) continue;
    const lines = readFileSync(file, "utf8").split("\n");
    let doc = [];
    lines.forEach((line, i) => {
      if (line.trimStart().startsWith("///")) { doc.push(line.trimStart().slice(3).trim()); if (doc.length > 3) doc.shift(); return; }
      const m = DECL.exec(line);
      if (m) {
        const nameText = split(m[2]);
        const docText = doc.join(" ").toLowerCase();
        const inName = words.filter((w) => has(nameText, w)).length;
        const inDoc = words.filter((w) => has(docText, w)).length;
        const score = inName * 3 + inDoc;
        if (inName > 0 || inDoc === words.length) hits.push({ score, kind: m[1], name: m[2], where: `${repo}/${relative(join(root, repo), file)}:${i + 1}`, doc: doc.join(" ").slice(0, 110) });
      }
      if (line.trim() !== "") doc = [];
    });
  }
};
// the forks of the F# compiler and of Fable are not ours to look into: what they hold is the host's, not the platform's
const FORKS = new Set(["fsharp", "Fable"]);
for (const entry of readdirSync(root, { withFileTypes: true })) {
  if (entry.isDirectory() && !FORKS.has(entry.name) && existsSync(join(root, entry.name, ".git"))) walk(join(root, entry.name), entry.name);
}
hits.sort((a, b) => b.score - a.score || (a.kind === "let" ? 1 : 0) - (b.kind === "let" ? 1 : 0));
console.log(`\nSources of the checkouts in ${root}: ${hits.length} declaration(s), best first`);
for (const h of hits.slice(0, max)) console.log(`  ${String(h.score).padStart(2)}  ${h.kind.padEnd(6)} ${h.name}  ${h.where}${h.doc ? "  — " + h.doc : ""}`);
if (hits.length === 0 && libs.length === 0) console.log("\nNothing.  Write it in the lowest layer its users can reach, and say in the commit: `Looked for: " + words.join(" ") + " -> nothing`.");
else console.log("\nFound something?  Use it, or say in the commit why not: `Looked for: " + words.join(" ") + " -> <what>`.");
