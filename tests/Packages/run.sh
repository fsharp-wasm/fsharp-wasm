#!/usr/bin/env bash
# A program that uses a NuGet package, compiled the way a user does it: the package is packed from a fixture, restored into an empty packages
# folder, its sources land in `out/fable_modules/` INSIDE the program's folder (the default of `--outDir out`), and the program runs.
#
# Why a suite of its own: the other suites compile libraries by path (a sibling checkout, a project reference), where the library's files are outside the
# program's folder.  A package's are inside it, and the compiler took them for the program's own files: functions kept their names (and were exported)
# instead of the file's prefix, so every call from the program to the package found nothing (`Unhandled import call 'isFinite$'`, 2026-11-27).
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"

dotnet build "$ROOT/tools/FSharp.Wasm.Cli" -c Release --nologo -v q > /dev/null
CLI="$ROOT/tools/FSharp.Wasm.Cli/bin/Release/net10.0/fsharp-wasm.dll"

DIR="$(mktemp -d)"; trap 'rm -rf "$DIR"' EXIT
mkdir "$DIR/feed" "$DIR/app" "$DIR/app2" "$DIR/app3" "$DIR/app4"
cp -r "$HERE/Pkg" "$DIR/pkg"
cp -r "$HERE/Cache" "$DIR/cache"
cp -r "$HERE/Tea" "$DIR/tea"
cp -r "$HERE/Top" "$DIR/top"
echo "==> Packing the fixtures..."
dotnet pack "$DIR/pkg" -c Release -o "$DIR/feed" --nologo -v q > /dev/null
dotnet pack "$DIR/cache" -c Release -o "$DIR/feed" --nologo -v q > /dev/null
dotnet pack "$DIR/tea" -c Release -o "$DIR/feed" --nologo -v q > /dev/null
# the base library as a package, from the checkout of it that this repository carries (a version of its own, so that no released package is what is tested)
dotnet pack "$ROOT/core/FSharp.Wasm.Core/FSharp.Wasm.Core.fsproj" -c Release -p:Version=0.0.1-fixture -o "$DIR/feed" --nologo -v q > /dev/null
dotnet pack "$ROOT/core/FSharp.Wasm.Core/FSharp.Wasm.Core.fsproj" -c Release -p:Version=0.0.2-fixture -o "$DIR/feed" --nologo -v q > /dev/null   # and a newer one (the fifth program)
# the same sources once more, as a library that names the base library as its dependency (restored from the feed that was just made)
dotnet pack "$DIR/cache" -c Release -p:WithCoreDependency=true -p:PackageId=Fixture.CacheDep -p:RestoreAdditionalProjectSources="$DIR/feed" -o "$DIR/feed" --nologo -v q > /dev/null
dotnet pack "$DIR/top" -c Release -p:RestoreAdditionalProjectSources="$DIR/feed" -o "$DIR/feed" --nologo -v q > /dev/null

cp "$HERE/Consumer/consumer.fs" "$HERE/Consumer/Consumer.fsproj" "$DIR/app/"
cat > "$DIR/app/nuget.config" <<XML
<configuration><packageSources><clear/><add key="local" value="$DIR/feed"/><add key="nuget.org" value="https://api.nuget.org/v3/index.json"/></packageSources></configuration>
XML

# an empty packages folder: the only Fixture.Pkg there is the one that was just packed
export NUGET_PACKAGES="$DIR/packages"
cd "$DIR/app"
echo "==> Compiling the program that uses it..."
dotnet "$CLI" . --outDir out --noCache
ls out/fable_modules/Fixture.Pkg.1.0.0/Numbers.fs > /dev/null   # the layout this test is about: the package's sources inside the program's folder
if command -v wasm-tools >/dev/null; then wasm-tools validate out/consumer.wasm --features gc; fi
node "$HERE/check.mjs" out/consumer.wasm

# the second program: the base library by its package, and a package whose sources use Dictionary and Queue but do not name the library as a dependency.
# The base library's sources have to be compiled first, wherever the program's props file puts them in the list.
cp "$HERE/Consumer2/consumer2.fs" "$HERE/Consumer2/Consumer2.fsproj" "$DIR/app2/"
cp "$DIR/app/nuget.config" "$DIR/app2/"
cd "$DIR/app2"
echo "==> Compiling the program that uses the package that uses Dictionary..."
dotnet "$CLI" . --outDir out --noCache
if command -v wasm-tools >/dev/null; then wasm-tools validate out/consumer2.wasm --features gc; fi
node "$HERE/check-cache.mjs" out/consumer2.wasm

# the third program: a package with a generic module value (`Cmd.none`), the shape of the Elmish library of the graphics stack.  The file is under the program's
# `fable_modules/`, and a call of its generic function is specialised there as it is for a file of a referenced project.
cp "$HERE/Consumer3/consumer3.fs" "$HERE/Consumer3/Consumer3.fsproj" "$DIR/app3/"
cp "$DIR/app/nuget.config" "$DIR/app3/"
cd "$DIR/app3"
echo "==> Compiling the program that uses the package with a generic module value..."
dotnet "$CLI" . --outDir out --noCache
if command -v wasm-tools >/dev/null; then wasm-tools validate out/consumer3.wasm --features gc; fi
node "$HERE/check-tea.mjs" out/consumer3.wasm

# the fourth program: it references only a library two hops above the base library (Fixture.Top, which uses Fixture.CacheDep, which names the base library as its
# dependency), with no PackageReference to the base library of its own.  The sources of the base library reach it through buildTransitive/ of its package (the build
# assets of a dependency stop at the first hop), and come first.
cp "$HERE/Consumer4/consumer4.fs" "$HERE/Consumer4/Consumer4.fsproj" "$DIR/app4/"
cp "$DIR/app/nuget.config" "$DIR/app4/"
cd "$DIR/app4"
echo "==> Compiling the program that has the base library only through a library two hops above it..."
dotnet "$CLI" . --outDir out --noCache
if command -v wasm-tools >/dev/null; then wasm-tools validate out/consumer4.wasm --features gc; fi
node "$HERE/check-cache.mjs" out/consumer4.wasm

# the fifth program: a project reference restores a base library of its own, older than the program's (a submodule that was not raised with the program).  NuGet gives .NET
# the program's version; the module has to be built from that one too, not from both (duplicate types, 2026-12-29).
cp -r "$HERE/Consumer5" "$DIR/five"
cp "$DIR/app/nuget.config" "$DIR/five/"
cd "$DIR/five/App"
echo "==> Compiling the program whose project reference restores an older base library..."
dotnet "$CLI" . --outDir out --noCache
if command -v wasm-tools >/dev/null; then wasm-tools validate out/consumer5.wasm --features gc; fi
node "$HERE/check-cache.mjs" out/consumer5.wasm
