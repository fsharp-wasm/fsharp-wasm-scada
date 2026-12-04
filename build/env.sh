# source build/env.sh — the environment of a build in this repository.
#
#   git submodule update --init          # lib/fsharp-wasm-core, lib/graphics, lib/runtime, lib/wasmecto
#
# FSHARP_WASM_CORE_DIR: where the projects find FSharp.Wasm.Core (it names the folder that holds FSharp.Wasm.Core/FSharp.Wasm.Core.fsproj): the submodule.
# The compiler is not a submodule: build/test.sh and build/build.sh take a release binary (FSHARP_WASM_BIN) or a checkout (FSHARP_WASM_DIR).
_scada_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
export FSHARP_WASM_CORE_DIR="${FSHARP_WASM_CORE_DIR:-$_scada_root/lib/fsharp-wasm-core}"
unset _scada_root
