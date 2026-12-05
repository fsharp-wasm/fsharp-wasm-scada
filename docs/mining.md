# The mining control room

One plant, many pages: the control room of a copper concentrator, simulated. It is the multi-page counterpart of the four-plant SCADA demo: where that one shows a plant after
plant, this one shows what an operator's screen is: an overview that stays up on the wall, a picture for each area, the alarm summary, trends, and a place to break things.
It runs in the browser as one WebAssembly GC module compiled by fsharp-wasm (`demos/Mining`); the page is in fsharp-wasm-runtime (`demos/mining`).

## What is in it

| project | what it is |
|---|---|
| `FSharp.Wasm.Scada.Mining` | the plant: the drives and their protections, the control loops, the points with their ISA-18.2 alarms, the process (tanks, mills, cyclones, thickeners, the water and air headers), the field faults |
| `FSharp.Wasm.Scada.Mimic` | the symbols of a process picture as scenes: motor, pump, conveyor, feeder, crusher, mill, cyclones, thickener, flotation cell, vessel, hopper, pile, valve; pipes with a flow that moves along them; readings |
| `FSharp.Wasm.Scada.Mining.Hmi` | the control room: the pages, the faceplates, the model and the app that a host holds |
| `demos/Mining` | the browser host: the exports that the runtime's `mount` calls, plus the counts a test reads |

The plant does not know that it is drawn. Its controller is a Structured Text program on the soft PLC of `FSharp.Wasm.Plc` (a task that scans every 500 ms, `Control.fs`); the field model
writes the measurements, reads what the controller asks for, and `FSharp.Wasm.Telemetry` looks at the readings for alarms. The screens read the plant and send it commands (a start, a
set point, an acknowledgement, a fault): they hold no process logic of their own.

## The pages

The menu is in the order the ore flows, then what looks across all of it. Each entry has its key (1 to 9) and shows how many alarms wait in it.

| key | page | what it shows |
|---|---|---|
| 1 | Overview | the figures a shift looks at first (throughput, concentrate, recovery, grade, power, availability; most with a sparkline), the plant as one flow from the ore to the concentrate and the tailings with each area's state and three readings, the utilities, the alarms that matter now, the buttons for the whole plant |
| 2 to 6 | Crushing, Milling, Flotation, Thickening, Utilities | the process picture of the area as on a P&ID (equipment with its tag, pipes with the flow as moving dots, instruments as bubbles in the colour of their alarm), and at its side the equipment as a list: the faceplate of the drive or the loop that is picked, and the dosing set points of the area |
| 7 | Alarms | the ISA-18.2 summary: what is active or waits for a person (the most important and the newest first), shelved alarms, and the journal |
| 8 | Trends | the last hour of the instruments that belong together, five groups, on `FSharp.Graphics.Plot` (a value axis at each side, alarm limits, a legend that switches a series off, a card under the pointer) |
| 9 | Simulator | the speed of the plant's time (1×, 5×, 20×, 60×) and six faults of the field (a crusher jam, a cyclone feed pump that fails, a blocked cyclone, the air blower that trips, the flocculant that is lost, the raw water that is lost), each with what it does |

An operator learns the plant by finding out from the screen what has gone wrong, and the alarm that comes first is rarely the cause: inject a fault and follow it.

A faceplate says what a drive or a loop is doing and offers the buttons an operator has for it; what the controller will not do (start a drive whose interlock is open) it says and does not
offer. A loop is switched between automatic and manual and given a set point (a slider); a drive can be taken to manual mode, where its start and stop buttons act on it alone.

## How it is built

- `view` is a pure function of the model and the clock, on the shell of `fsharp-wasm-gui` (the header, the menu with the alarms that wait in each area, the alarm banner, the status bar).
  The `App` object is what a host holds: it advances the plant by the time that has passed and builds the scene. A message is handled at once, so what a click does is on the screen in the next frame.
- The id of a page is the id of its item in the menu (`Pages`); every page is built at the sizes a window can have, and the described elements (what a screen reader is told) have ids of their own.
- The look is in one place (`Look`: how a number is written, what a reading and an alarm look like, the pill of a state), the symbols in `Mimic`. A page draws what is its own.
- The plant has run for half an hour of its own time when the page opens, so the screen shows a concentrator at work; the trend of an instrument therefore starts a little more than half an hour back.

## Tests

`tests/Scada.Tests/MiningHmiTests.fs`: every page at every window size (with a plant that is quiet and with one in trouble), unique ids, reaching every control that is on, the menu and the
selection, the alarm flow from the plant to the banner and back (acknowledged by a click), the faceplates, the trend page, the simulator, and the host. The same suites run under .NET and,
compiled by fsharp-wasm, as WebAssembly GC (`bash build/test.sh`): 136 of 136 under both, measured 2026-12-05 (the whole repository, with the PLC and telemetry suites).

The page itself is driven in a real Chromium by `tests/e2e/mining.mjs` of fsharp-wasm-runtime: boot and paint, the nine pages by key and by click, the plant's clock, and a fault injected on
the simulator that becomes an alarm which waits for a person until it is acknowledged (13 checks, 2026-12-05).

## Build

```bash
source build/env.sh
FSHARP_WASM_DIR=../fsharp-wasm bash build/build.sh Mining   # dist/demos/Mining/Mining.wasm: 886 KB, 587 KB without its names (2026-12-05)
```

## What is not yet in it

- The other plants (corrugated board, bottling, sand sorting) are still drawn by the older `FSharp.Wasm.Scada.Hmi`; they move onto `Mimic` and the shell one by one, and the sand sorting
  plant, which exists in both older demos, becomes one `Plants.sand`.
- Each process picture is drawn once in a design space of its own and scaled to the window; there is no separate layout for a narrow window yet.
- Labels in a crowded picture can touch the equipment next to them (seen on the milling page, 2026-12-05).
