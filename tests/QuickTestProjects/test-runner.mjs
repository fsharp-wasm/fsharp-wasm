// QuickTestProjects runner: the same file name in several projects.
import { readFileSync } from "node:fs";
import { resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const { instance } = await WebAssembly.instantiate(readFileSync(resolve(here, "output", "Shared", "Linked.wasm")), { env: { consolePrint: () => {} } });
const exp = instance.exports;

let pass = 0, fail = 0;
const check = (label, expected, actual) => {
  if (expected === actual) { console.log(`  ✓  ${label}: ${actual}`); pass++; }
  else { console.error(`  ✗  ${label}: expected ${expected}, got ${actual}`); fail++; }
};

check("Look.number of two projects", 45, exp.sums());
check("Look.scale of two projects", 709, exp.scales());
check("a function only one of them has", 101, exp.onlyInA());
check("Look.describe of two projects", 65066, exp.words());
check("Look.number of the program", 3, exp.ofTheProgram());
check("a package inside the program's folder keeps its own functions", 1400, exp.ofThePackage());
check("and they are no exports of the program", undefined, exp.shelved);
check("a linked file outside the project is the program's own", 7, exp.ofALinkedFile?.());
check("one that is not the last file exports what it names for the host", 8, exp.fromAnEarlyFile?.());
check("and nothing else of it", undefined, exp.early);
check("the program calls both kinds of its functions", 107, exp.callsTheEarlyFile?.());
check("a referenced project's functions are no exports of the program", undefined, exp.only);
check("a generic of a library does not see the locals of its caller", 53, exp.callerNames?.());

console.log(`\n${pass} passed, ${fail} failed`);
process.exit(fail === 0 ? 0 : 1);
