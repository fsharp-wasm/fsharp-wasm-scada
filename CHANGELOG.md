# Changelog

All notable changes to this repository are documented here (newest first).

## [Unreleased]

### Added
- **`FSharp.Wasm.Scada.Hmi` and the two demos**, 2026-12-04: the drawing code of the SCADA demo (the brand read from the page, numbers and text, belt, roll, tank, ground) as a library, and the demos (`demos/Scada`, four plants;
  `demos/Plc`, a sand sorting plant run by a Structured Text program) moved from fsharp-wasm-runtime, whose build takes them from here. Both modules validate; their behaviour checks (`tests/e2e/demos.mjs` of the runtime) pass: 16 for the PLC, the SCADA's all.
- **The repository**, 2026-12-04: `FSharp.Wasm.Plc` (IEC 61131-3 Structured Text) and `FSharp.Wasm.Telemetry` (tags, ISA-18.2 alarms, historian) moved here from fsharp-wasm-core, with their suites
  (`tests/Scada.Tests`, 71 checks: 13 telemetry, 58 PLC). Measured 2026-12-04: all 71 pass under .NET (`bash build/test.sh dotnet`) and compiled by fsharp-wasm to WebAssembly GC and run in Node
  (`bash build/test.sh wasm`; compiler b09318a).
