# FSharp.Wasm.Scada.Hmi

What the process pictures of the demos are drawn with, on a 2D canvas through the runtime's `Browser.Canvas`. It draws; what a value is worth, when it alarms and what a controller does with it
is `FSharp.Wasm.Telemetry` and `FSharp.Wasm.Plc`. The SCADA demo and the PLC demo draw with it and do not repeat any of it.

## The parts

`Draw` (the picture of a plant):

| part | what it is |
|---|---|
| `Brand`, `readBrand` | the colours as the page has them, read from its CSS custom properties (`--fw-*`), so the theme of the page is the theme of the picture |
| `ground` | the drawing board: a fine grid (stronger every fifth line), the floor, a vignette |
| `box`, `sheen` | a solid part: flat brand colour, light over it, a soft shadow, an edge |
| `belt`, `roll` | a belt with the rolls at its ends, turning as far as the belt has run; a metal disc with spokes |
| `tank` | glass with a liquid shaded to the bottom, a surface that moves, a scale, the light of the glass |
| `pipe`, `valve` | a pipe through points with the flow that runs in it; a control valve filled with its tone as far as it is open |
| `lamp`, `readout` | a lens that glows while it is on; the card of a reading with the tone of its alarm (it flashes while the alarm waits for a person) |

`Page` (what a page of them needs): `el` and `canvas` look an element or a 2D context up once, `esc` escapes text for HTML.

## Two rules

1. **Light, not colour.** A part is its flat brand colour with white and black laid over it at a low alpha. That holds in any theme and needs no colour arithmetic.
2. **A handle is given back.** Every object the runtime hands to the module (an element, a context, a gradient) is a handle in a store of the page, and it stays until it is dropped. A frame that
   looks its canvas up, or makes a gradient, and does not give it back leaves handles behind in every frame. The parts use `fillLinear` and `fillRadial` of `Browser.Canvas`, which set the style and
   give the gradient back at once; the pages use `Page.el` and `Page.canvas`, which look up once. `tests/e2e/demos.mjs` of the runtime asserts that the number of handles is steady over 1.5 s of
   animation (before this rule: 1 440 handles more in 1.5 s with the gradients not given back, and 375 for two canvases looked up in every frame; measured 2026-12-04).

## Not here

The instruments with a value to read (a dial, a level, a lamp with a name for assistive technology, a sparkline, a key figure) are scenes of the scene graph, `FSharp.Graphics.Charts.Instruments` of
fsharp-wasm-graphics, and are named for a screen reader. The parts here are the picture of a plant, drawn directly. The two plants that exist in both demos (the sand sorting plant is drawn in
the SCADA demo and in the PLC demo) are a duplicate to merge: one `Plants.sand` of a view record, drawn by both.
