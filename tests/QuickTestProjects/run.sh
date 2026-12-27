#!/usr/bin/env bash
# QuickTestProjects: files with the same name in different projects.  A QuickTest compiles one project, so it cannot show a fault in how the functions of the files of REFERENCED
# projects are named (a file's functions carry the file's name); this one compiles a program that references two projects, each with a Look.fs, has a Look.fs of its own and one in an
# extracted NuGet package under its folder (App/nuget/).
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
HERE="$(cd "$(dirname "$0")" && pwd)"
OUT="$HERE/output"

echo ""
echo "=== 1/3  Compiling F# → WasmGc ==="
# a module of an earlier run must not pass for this one's
rm -rf "$OUT"
# the module is named after the last file of the build, which here is linked from outside the project
MODULE="$OUT/Shared/Linked.wasm"
dotnet run --project "$ROOT/tools/FSharp.Wasm.Cli" -- "$HERE/App" --outDir "$OUT" --noCache

echo ""
echo "=== 2/3  Validating WASM binary ==="
if command -v wasm-tools &>/dev/null; then
    wasm-tools validate "$MODULE" --features gc
    echo "    ✅ wasm-tools validate passed"
else
    echo "    ⚠️  wasm-tools not found — skipping validation"
fi

echo ""
echo "=== 3/3  Running the checks ==="
node --experimental-wasm-exnref "$HERE/test-runner.mjs"
