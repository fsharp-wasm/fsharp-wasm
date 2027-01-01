#!/usr/bin/env bash
# A program the backend cannot compile ends in a diagnostic that names the cause: not in a crash, not in a module.
# Each case is cases/<name>.fs; its first line is `// expect: <text the compiler's output must contain>`, `// warns: <text>` for a program that compiles
# and is told about it, or `// silent: <what it is about>` for one that compiles without a warning.  What compiles has a text format that `wasm-tools`
# (when it is there) accepts: the built-in encoder, which stands in for it, hides a call of a function that was never emitted.
set -uo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
HERE="$ROOT/tests/Diagnostics"
CLI="$ROOT/tools/FSharp.Wasm.Cli"
dotnet build "$CLI" -v q --nologo >/dev/null || exit 1

failed=0
for case in "$HERE"/cases/*.fs; do
    name=$(basename "$case" .fs)
    dir="$HERE/output/$name"
    rm -rf "$dir" && mkdir -p "$dir"
    printf '<Project Sdk="Microsoft.NET.Sdk">\n  <PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup>\n  <ItemGroup><Compile Include="%s" /></ItemGroup>\n</Project>\n' "$case" > "$dir/$name.fsproj"
    # a case that takes this long is a failure too (work that doubles with the depth of a program never ends)
    log=$(timeout 180 dotnet run --no-build --project "$CLI" -- "$dir" --outDir "$dir/out" --noCache 2>&1)
    code=$?
    first=$(sed -n '1p' "$case")
    case "$first" in
        "// silent: "*) [ "$code" = 0 ] && ! grep -qi "warning" <<<"$log" ;;
        "// warns: "*)  [ "$code" = 0 ] && grep -qF -- "${first#*: }" <<<"$log" ;;
        *)              [ "$code" = 1 ] && grep -qF -- "${first#*: }" <<<"$log" ;;
    esac
    if [ $? = 0 ] && ! grep -qF -- "parse rejected" <<<"$log"; then
        echo "  ✓ $name"
    else
        echo "  ✗ $name (exit $code)"
        tail -n 20 <<<"$log"
        failed=1
    fi
done
exit $failed
