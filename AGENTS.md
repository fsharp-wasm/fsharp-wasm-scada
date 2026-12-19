# AGENTS.md

How we work is written down once, in the compiler repository: **https://github.com/fsharp-wasm/fsharp-wasm/blob/develop/AGENTS.md**. Read it first; it applies here. What matters most:

- **The compiler comes first**: a fault found while building on the stack is fixed in the compiler (fsharp-wasm), never worked around here; this repository is written the natural way.
- Work on `develop`; `main` takes changes by pull request only (2026-12-19; section 5 of the central file); never rewrite pushed history.
- Author and committer **Sascha Dewald** (the git identity of the machine), with the `Co-Authored-By` trailer.
- Do not write it twice: look for what exists in a lower layer first.
- Claims are measured and dated; answers to the maintainer are in German; code, comments and commits in English.
- Nothing outward-facing (deploy, release, pull request, issue) without his go.

This repository: SCADA and programmable control on the platform: `FSharp.Wasm.Plc` (IEC 61131-3 Structured Text: scan cycles, tasks, the standard function blocks, the process image, forcing, online change, the tasks supervised by the actors of core), `FSharp.Wasm.Telemetry` (tags with quality, the ISA-18.2 alarm, the historian), the HMI library that draws a plant, the engineering environment (project tree, editor, watch, trend), and the demos that run them. Tests run under .NET and as WebAssembly GC (`bash build/test.sh`); the compiler's Dogfood gate `scada` compiles the same suites.
