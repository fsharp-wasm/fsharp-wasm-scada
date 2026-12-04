# Changelog

All notable changes to this repository are documented here (newest first).

## [Unreleased]

### Added
- **A design pass over the process pictures**, 2026-12-04: every solid part is its flat brand colour with light laid over it, a soft shadow and an edge (`box`, `sheen`); new parts `pipe` (the flow runs in it),
  `valve` (filled as far as it is open), `lamp` (glows while on) and `readout` (the card of a reading, in the tone of its alarm); the `tank` is glass with a shaded liquid and a scale, the `belt` has its
  rolls at the ends, the `ground` is a drawing board with a grid and a vignette. `FSharp.Wasm.Scada.Hmi.Page` looks the elements and canvases of a page up once: the demos asked for their canvas in every frame and
  left two handles behind in every frame (375 more in 1.5 s for the PLC page, 192 for the SCADA page). The runtime pin moves to f928a29 (`fillLinear`, `fillRadial`: a gradient is given back; without that,
  1 440 handles more in 1.5 s) and the core pin to b06afc4. See [docs/hmi.md](docs/hmi.md). The SCADA page still draws at 60.3 fps in headless Chromium (vsync-bound, so this shows no headroom).
- **`FSharp.Wasm.Scada.Hmi` and the two demos**, 2026-12-04: the drawing code of the SCADA demo (the brand read from the page, numbers and text, belt, roll, tank, ground) as a library, and the demos (`demos/Scada`, four plants;
  `demos/Plc`, a sand sorting plant run by a Structured Text program) moved from fsharp-wasm-runtime, whose build takes them from here. Both modules validate; their behaviour checks (`tests/e2e/demos.mjs` of the runtime) pass: 16 for the PLC, the SCADA's all.
- **The repository**, 2026-12-04: `FSharp.Wasm.Plc` (IEC 61131-3 Structured Text) and `FSharp.Wasm.Telemetry` (tags, ISA-18.2 alarms, historian) moved here from fsharp-wasm-core, with their suites
  (`tests/Scada.Tests`, 71 checks: 13 telemetry, 58 PLC). Measured 2026-12-04: all 71 pass under .NET (`bash build/test.sh dotnet`) and compiled by fsharp-wasm to WebAssembly GC and run in Node
  (`bash build/test.sh wasm`; compiler b09318a).
