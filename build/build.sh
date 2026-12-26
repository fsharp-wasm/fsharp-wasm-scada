#!/usr/bin/env bash
# build.sh — compile the demos to WebAssembly GC:  dist/demos/<Name>/<Name>.wasm
#
#   bash build/build.sh [Scada|Plc|Mining]       # default: all
#
# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`), restored here; `wasm-tools` must be on the PATH.  The pages that run the modules are in
# fsharp-wasm-runtime (demos/scada, demos/plc); its build.js builds them from here (FSHARP_WASM_SCADA_DIR) and puts them on the site.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }
cd "$ROOT"
dotnet tool restore > /dev/null
for name in "${@:-Scada Plc Mining}"; do
  for n in $name; do
    OUT="$ROOT/dist/demos/$n"; mkdir -p "$OUT"
    # the compiler wants the reference assemblies of the project references on disk
    dotnet build "$ROOT/demos/$n" -c Release --nologo -v q > /dev/null
    ${FW_WASM:-dotnet fsharp-wasm} "$ROOT/demos/$n" --outDir "$OUT" --noCache
    for f in "$OUT"/*.wasm; do wasm-tools validate "$f" --features all; echo "built: $f ($(wc -c < "$f") bytes)"; done
  done
done
