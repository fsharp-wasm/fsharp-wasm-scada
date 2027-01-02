module FSharp.Wasm.Scada.Hmi.Draw

// What the process pictures of the demos have in common: the brand as the page has it (read from its CSS custom properties, so that the theme of the page is the theme of the
// picture), a few numbers, and the parts a plant is drawn with: the ground, a belt, a roll, a tank, a pipe, a valve, a lamp and a reading.  The SCADA and the PLC demo draw with
// these and do not repeat them.
//
// Every part is its flat brand colour with light laid over it (white and black at a low alpha, so it holds in any theme), a soft shadow under it, and an edge.  A gradient is a handle
// of the runtime: `fillLinear` and `fillRadial` give it back at once, so a frame makes no garbage.  The instruments with a value to read (dial, level, sparkline) are the scenes of
// FSharp.Graphics.Charts `Instruments`; the parts here are the picture of the plant.

open System
open Browser.Dom
open Browser.Canvas

let width = 960.0
let height = 420.0
/// the plants are drawn on a ground at 470; the canvas shows from 100 down, so that the picture fills it
let top = 100.0

// ── the brand, as the page has it ──────────────────────────────────

type Brand =
    { Page: string; Surface: string; Raised: string; Line: string; Control: string; Text: string; Muted: string
      Primary: string; Accent: string; Signal: string; Success: string; Warning: string; Danger: string; OnPrimary: string }

let readBrand () : Brand =
    let v (name: string) = cssVar ("--fw-" + name)
    { Page = v "page"; Surface = v "surface"; Raised = v "raised"; Line = v "line"; Control = v "control"; Text = v "text"; Muted = v "muted"
      Primary = v "primary"; Accent = v "accent"; Signal = v "signal"; Success = v "success"; Warning = v "warning"; Danger = v "danger"; OnPrimary = v "on-primary" }

// ── numbers ────────────────────────────────────────────────────────

let clamp (lo: float) (hi: float) (v: float) : float = max lo (min hi v)
let fmod (x: float) (m: float) : float = x - Math.Floor(x / m) * m
let step01 (v: float) : float = clamp 0.0 1.0 v

/// 12.3 with one decimal, 12 with none: text for a value (no culture, no surprises).
let fmt (decimals: int) (v: float) : string =
    let p = if decimals <= 0 then 1.0 elif decimals = 1 then 10.0 else 100.0
    // 64 bits: a value of a few billion times ten is more than an int holds (it was written as 214748364.7 for a billion)
    let n = int64 (Math.Round(Math.Abs v * p))
    let sign = if v < 0.0 && n <> 0L then "-" else ""
    if decimals <= 0 then sign + string n
    else
        let whole = n / int64 p
        let frac = int (n % int64 p)
        let fracText = if decimals = 1 then string frac else (if frac < 10 then "0" + string frac else string frac)
        sign + string whole + "." + fracText

let clock (t: float) : string =
    let s = int t
    let m = s / 60
    let r = s % 60
    (if m < 10 then "0" else "") + string m + ":" + (if r < 10 then "0" else "") + string r


/// a path of rounded rectangle, ready to fill, stroke or clip
let rr (c: Context2D) (x: float) (y: float) (w: float) (h: float) (r: float) : unit =
    beginPath c
    roundRect c x y w h r

/// the light every solid part shares, laid over its flat colour: from the top, a lit edge, then a shade to the bottom
let sheen (c: Context2D) (x: float) (y: float) (w: float) (h: float) (r: float) : unit =
    withState c (fun () ->
        rr c x y w h r
        clip c
        fillLinear c x y x (y + h) [ 0.0, "rgba(255,255,255,0.20)"; 0.45, "rgba(255,255,255,0.03)"; 1.0, "rgba(0,0,0,0.20)" ]
        fillRect c x y w h)

let box (c: Context2D) (x: float) (y: float) (w: float) (h: float) (r: float) (fillColor: string) (lineColor: string) : unit =
    withState c (fun () ->
        setShadow c "rgba(0,0,0,0.30)" 8.0 0.0 3.0
        rr c x y w h r
        setFillStyle c fillColor
        fill c)
    sheen c x y w h r
    rr c x y w h r
    setStrokeStyle c lineColor
    setLineWidth c 2.0
    stroke c

let text (c: Context2D) (b: Brand) (s: string) (x: float) (y: float) (size: int) (color: string) (align: string) : unit =
    setFont c (string size + "px Inter, system-ui, sans-serif")
    setFillStyle c color
    setTextAlign c align
    setTextBaseline c "alphabetic"
    fillText c s x y

let circle (c: Context2D) (x: float) (y: float) (r: float) : unit =
    beginPath c
    arc c x y r 0.0 (2.0 * Math.PI)

/// a roll: a metal disc with spokes that turn
let roll (c: Context2D) (b: Brand) (x: float) (y: float) (r: float) (angle: float) (fillColor: string) : unit =
    circle c x y r
    setFillStyle c fillColor
    fill c
    fillRadial c (x - r * 0.35) (y - r * 0.35) (r * 0.1) x y r [ 0.0, "rgba(255,255,255,0.35)"; 1.0, "rgba(0,0,0,0.28)" ]
    fill c
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c
    for k in 0 .. 3 do
        let a = angle + float k * Math.PI / 2.0
        beginPath c
        moveTo c x y
        lineTo c (x + r * 0.85 * Math.Cos a) (y + r * 0.85 * Math.Sin a)
        stroke c
    circle c x y (r * 0.2)
    setFillStyle c b.Control
    fill c

/// a belt that carries its load: ticks that run with the speed, lumps on it, and the rolls at its ends, turning as far as the belt has run
let belt (c: Context2D) (b: Brand) (x: float) (y: float) (w: float) (h: float) (phase: float) (loaded: bool) : unit =
    let r = h / 2.0
    box c x y w h r b.Raised b.Control
    withState c (fun () ->
        rr c x y w h r
        clip c
        setStrokeStyle c b.Line
        setLineWidth c 2.0
        let gap = 18.0
        let off = fmod phase gap
        for i in -1 .. int (w / gap) + 1 do
            let tx = x + float i * gap + off
            beginPath c
            moveTo c tx (y + 2.0)
            lineTo c (tx + 6.0) (y + h - 2.0)
            stroke c
        if loaded then
            setFillStyle c b.Text
            for i in 0 .. int (w / 41.0) do
                let lx = x + fmod (float i * 41.0 + phase) w
                circle c lx (y + h / 2.0 + (if i % 2 = 0 then -1.5 else 1.5)) (3.0 + float (i % 3))
                fill c)
    for rx in [ x + r; x + w - r ] do
        roll c b rx (y + r) (r - 1.5) (phase / r) b.Control

/// a tank with its level: glass with a liquid that is shaded to the bottom and whose surface moves, a mark at every quarter, and the light of the glass
let tank (c: Context2D) (b: Brand) (time: float) (x: float) (y: float) (w: float) (h: float) (level: float) (liquid: string) : unit =
    box c x y w h 8.0 b.Surface b.Control
    withState c (fun () ->
        rr c x y w h 8.0
        clip c
        let surface = y + h * (1.0 - clamp 0.0 1.0 level)
        let wave (k: int) = surface + 2.0 * Math.Sin(time * 3.0 + float k)
        beginPath c
        moveTo c x (wave 0)
        for k in 1 .. 12 do
            lineTo c (x + w * float k / 12.0) (wave k)
        lineTo c (x + w) (y + h)
        lineTo c x (y + h)
        closePath c
        setFillStyle c liquid
        setGlobalAlpha c 0.8
        fill c
        setGlobalAlpha c 1.0
        fillLinear c x surface x (y + h) [ 0.0, "rgba(255,255,255,0.22)"; 1.0, "rgba(0,0,0,0.30)" ]
        fill c
        // a line of light on the surface
        beginPath c
        moveTo c x (wave 0)
        for k in 1 .. 12 do
            lineTo c (x + w * float k / 12.0) (wave k)
        setStrokeStyle c "rgba(255,255,255,0.55)"
        setLineWidth c 1.5
        stroke c
        // the marks of a scale
        setStrokeStyle c b.Line
        setLineWidth c 1.0
        for q in 1 .. 3 do
            let my = y + h * float q / 4.0
            beginPath c
            moveTo c (x + w - 12.0) my
            lineTo c (x + w - 2.0) my
            stroke c
        // the glass: light on the left, a little shade on the right
        fillLinear c x y (x + w) y [ 0.0, "rgba(255,255,255,0.22)"; 0.2, "rgba(255,255,255,0.03)"; 0.8, "rgba(255,255,255,0.0)"; 1.0, "rgba(0,0,0,0.16)" ]
        fillRect c x y w h)
    rr c x y w h 8.0
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c

/// a pipe through the points; while it flows (0 to 1) ticks of the colour run along it, `phase` pixels on
let pipe (c: Context2D) (b: Brand) (points: (float * float) list) (flow: float) (phase: float) (color: string) : unit =
    let path () =
        beginPath c
        points |> List.iteri (fun i (x, y) -> if i = 0 then moveTo c x y else lineTo c x y)
    withState c (fun () ->
        setLineJoin c "round"
        setLineCap c "round"
        path ()
        setStrokeStyle c b.Control
        setLineWidth c 12.0
        stroke c
        path ()
        setStrokeStyle c b.Raised
        setLineWidth c 8.0
        stroke c
        if flow > 0.0 then
            path ()
            setStrokeStyle c color
            setLineWidth c 3.0
            setGlobalAlpha c (0.35 + 0.65 * step01 flow)
            setLineDash c [ 9.0; 13.0 ]
            setLineDashOffset c (-phase)
            stroke c)

/// a control valve: two triangles that meet at the stem, filled with the tone as far as it is open, and the handwheel above it
let valve (c: Context2D) (b: Brand) (x: float) (y: float) (size: float) (opening: float) (tone: string) : unit =
    let bowtie () =
        beginPath c
        moveTo c (x - size) (y - size * 0.6)
        lineTo c x y
        lineTo c (x - size) (y + size * 0.6)
        closePath c
        moveTo c (x + size) (y - size * 0.6)
        lineTo c x y
        lineTo c (x + size) (y + size * 0.6)
        closePath c
    bowtie ()
    setFillStyle c b.Raised
    fill c
    if opening > 0.0 then
        withState c (fun () ->
            setFillStyle c tone
            setGlobalAlpha c (0.25 + 0.75 * step01 opening)
            fill c)
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    setLineJoin c "round"
    stroke c
    beginPath c
    moveTo c x y
    lineTo c x (y - size * 1.1)
    stroke c
    box c (x - size * 0.55) (y - size * 1.4) (size * 1.1) (size * 0.32) 3.0 b.Raised b.Control

/// a lamp: a lens that glows in its colour while it is on, with the name beside it
let lamp (c: Context2D) (b: Brand) (x: float) (y: float) (label: string) (on: bool) (color: string) : unit =
    withState c (fun () ->
        if on then setShadow c color 14.0 0.0 0.0
        circle c x y 8.0
        setFillStyle c (if on then color else b.Raised)
        fill c)
    setStrokeStyle c (if on then color else b.Control)
    setLineWidth c 2.0
    stroke c
    circle c (x - 2.5) (y - 3.0) 2.5
    setFillStyle c (if on then "rgba(255,255,255,0.6)" else "rgba(255,255,255,0.12)")
    fill c
    text c b label (x + 16.0) (y + 4.0) 12 b.Text "left"

/// a reading beside the part of the plant it belongs to: the name, the value, and the tone of its alarm (the edge); `alert` makes the card flash in that tone
let readout (c: Context2D) (b: Brand) (name: string) (value: string) (x: float) (y: float) (tone: string) (alert: bool) : unit =
    box c x y 130.0 40.0 8.0 (if alert then tone else b.Surface) tone
    text c b name (x + 8.0) (y + 15.0) 11 (if alert then b.OnPrimary else b.Muted) "left"
    text c b value (x + 8.0) (y + 33.0) 15 (if alert then b.OnPrimary else b.Text) "left"

/// the drawing board: a fine grid, the floor at 470, and a vignette that holds the picture together
let ground (c: Context2D) (b: Brand) : unit =
    setFillStyle c b.Page
    fillRect c 0.0 0.0 width 550.0
    withState c (fun () ->
        setStrokeStyle c b.Line
        setLineWidth c 1.0
        let line (x0: float) (y0: float) (x1: float) (y1: float) (strong: bool) =
            setGlobalAlpha c (if strong then 0.30 else 0.14)
            beginPath c
            moveTo c x0 y0
            lineTo c x1 y1
            stroke c
        for i in 0 .. 24 do
            line (float i * 40.0) 0.0 (float i * 40.0) 470.0 (i % 5 = 0)
        for j in 0 .. 11 do
            line 0.0 (float j * 40.0 + 30.0) width (float j * 40.0 + 30.0) (j % 5 = 0))
    fillLinear c 0.0 470.0 0.0 550.0 [ 0.0, b.Surface; 1.0, b.Page ]
    fillRect c 0.0 470.0 width 80.0
    setStrokeStyle c b.Line
    setLineWidth c 2.0
    beginPath c
    moveTo c 0.0 470.0
    lineTo c width 470.0
    stroke c
    fillRadial c (width / 2.0) 300.0 160.0 (width / 2.0) 300.0 640.0 [ 0.0, "rgba(0,0,0,0)"; 1.0, "rgba(0,0,0,0.22)" ]
    fillRect c 0.0 0.0 width 550.0
