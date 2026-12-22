// node instantiate.mjs <module.wasm>: instantiates a module of one domain (which runs its initialisation).  The host
// functions a domain declares are not called here, so each is answered by a function that does nothing.
import { readFileSync } from 'node:fs';

const module = await WebAssembly.compile(readFileSync(process.argv[2]), { builtins: ['js-string'] });
const imports = {};

for (const { module: from, name, kind } of WebAssembly.Module.imports(module))
    if (kind === 'function') (imports[from] ??= {})[name] = () => 0;

await WebAssembly.instantiate(module, imports);
