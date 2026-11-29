// node check-cache.mjs <module.wasm>: the module of a program that uses a package whose sources use Dictionary and Queue, run.
import { readFileSync } from "node:fs";

const { instance } = await WebAssembly.instantiate(readFileSync(process.argv[2]), {});
const want = { count: 2, lookups: 11 };
let failed = 0;
for (const [name, expected] of Object.entries(want)) {
  const got = instance.exports[name]?.();
  const ok = got === expected;
  console.log(`${ok ? "✓" : "✗"} ${name}: ${got} (expected ${expected})`);
  if (!ok) failed++;
}
process.exit(failed ? 1 : 0);
