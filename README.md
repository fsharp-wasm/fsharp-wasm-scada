# fsharp-wasm-scada

<!-- status -->
[![CI](https://github.com/fsharp-wasm/fsharp-wasm-scada/actions/workflows/ci.yml/badge.svg?branch=develop)](https://github.com/fsharp-wasm/fsharp-wasm-scada/actions/workflows/ci.yml) · [Status of every repository](https://fsharp-wasm.github.io/status/)
<!-- /status -->

<!-- platform -->
> **Part of the [fsharp-wasm platform](https://fsharp-wasm.github.io/projects/)**: applications. Builds on [core](https://github.com/fsharp-wasm/fsharp-wasm-core), [graphics](https://github.com/fsharp-wasm/fsharp-wasm-graphics), [runtime](https://github.com/fsharp-wasm/fsharp-wasm-runtime). It is a gate of the compiler.
> [All projects](https://fsharp-wasm.github.io/projects/) · [Roadmap](https://fsharp-wasm.github.io/docs/roadmap/) · [Tests](https://fsharp-wasm.github.io/tests/) · [Benchmarks](https://fsharp-wasm.github.io/benchmarks/) · [Live demos](https://fsharp-wasm.github.io/demos/)

SCADA and programmable control, written in F# and compiled to WebAssembly GC by [fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm): a **soft PLC for IEC 61131-3 Structured Text**
(the language of CODESYS), the **telemetry** a SCADA screen needs (tags with quality, the ISA-18.2 alarm, the historian), the **HMI** that draws a plant, and the engineering environment
that edits, downloads, watches and forces a program. The same sources run under .NET and in the browser or on an edge host.

| path | what it is |
|---|---|
| `src/FSharp.Wasm.Plc` | the soft PLC: lexer, parser with positions and error recovery, a type check after the standard, scan cycles of cyclic tasks on a clock the caller gives, the standard function blocks (TON, TOF, TP, R_TRIG, F_TRIG, SR, RS, CTU, CTD, CTUD, PID), the process image (`AT %IX0.0`), watching, writing and forcing, online change; the tasks are processes under the supervisor of `FSharp.Wasm.Actors` ([docs/plc.md](docs/plc.md)) |
| `src/FSharp.Wasm.Telemetry` | samples with a quality, limits with a deadband and a delay, the life of an alarm after ISA-18.2, the compression of a history ([docs/telemetry.md](docs/telemetry.md)) |
| `src/FSharp.Wasm.Scada.Hmi` | what a process picture is drawn with on a 2D canvas (through the runtime's `Browser.Canvas`): the brand as the page has it, numbers and text for values, the parts of a plant (belt, roll, tank, pipe, valve, lamp, reading) and what a page of them needs; see [docs/hmi.md](docs/hmi.md) |
| `demos/Scada`, `demos/Plc` | the control room of four plants (alarms from Telemetry) and a sand sorting plant run by a Structured Text program (the controller is the PLC); the pages are in fsharp-wasm-runtime, which builds the modules from here (`FSHARP_WASM_SCADA_DIR`) |
| `tests/Scada.Tests`, `tests/Scada.WasmTests` | the suites, written with Wasmecto: run under .NET and compiled to WebAssembly GC, the same sources |
| `lib/fsharp-wasm-core`, `lib/graphics`, `lib/runtime`, `lib/wasmecto` | submodules: the base library and the supervisor, the instruments and charts, the JavaScript glue, the test framework |

## Build and run

```bash
git submodule update --init
source build/env.sh                                    # FSHARP_WASM_CORE_DIR

bash build/test.sh dotnet                              # the suites under .NET
dotnet build FSharp.Wasm.Scada.slnx -c Release         # libraries and demos under .NET

# as WebAssembly GC: a compiler, and wasm-tools on the PATH
export FSHARP_WASM_BIN=/path/to/fsharp-wasm            # the binary of a release, or
export FSHARP_WASM_DIR=/path/to/fsharp-wasm            # a checkout (needs FSHARP_COMPILER, the patched fsc.dll)
bash build/test.sh wasm
bash build/build.sh                                    # dist/demos/<Name>/<Name>.wasm
```

The compiler is deliberately not a submodule: the siblings of fsharp-wasm take it as a release binary.

## What it is not

Only Structured Text (no Ladder, Function Block Diagram, Sequential Function Chart or Instruction List), and a simulation and engineering tool, not a real-time controller: the clock is the caller's,
and no claim is made about jitter or a fieldbus. See [docs/plc.md](docs/plc.md) for the list.

## Provenance and licence

Apache-2.0. `FSharp.Wasm.Plc` and `FSharp.Wasm.Telemetry` were written in fsharp-wasm-core and moved here (see NOTICE).
