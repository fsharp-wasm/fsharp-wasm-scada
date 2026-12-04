module FSharp.Wasm.Scada.Hmi.Draw

// What the process pictures of the demos have in common: the brand as the page has it (read from its CSS custom properties, so that the theme of the page is the theme of the
// picture), a few numbers, and the parts a plant is drawn with: a belt, a roll, a tank, the ground.  The SCADA and the PLC demo draw with these and do not repeat them.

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
    let n = int (Math.Round(Math.Abs v * p))
    let sign = if v < 0.0 && n <> 0 then "-" else ""
    if decimals <= 0 then sign + string n
    else
        let whole = n / int p
        let frac = n % int p
        let fracText = if decimals = 1 then string frac else (if frac < 10 then "0" + string frac else string frac)
        sign + string whole + "." + fracText

let clock (t: float) : string =
    let s = int t
    let m = s / 60
    let r = s % 60
    (if m < 10 then "0" else "") + string m + ":" + (if r < 10 then "0" else "") + string r


let rr (c: Context2D) (x: float) (y: float) (w: float) (h: float) (r: float) : unit =
    beginPath c
    roundRect c x y w h r

let box (c: Context2D) (x: float) (y: float) (w: float) (h: float) (r: float) (fillColor: string) (lineColor: string) : unit =
    rr c x y w h r
    setFillStyle c fillColor
    fill c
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


/// a belt that carries its load: ticks that run with the speed, and lumps on it
let belt (c: Context2D) (b: Brand) (x: float) (y: float) (w: float) (h: float) (phase: float) (loaded: bool) : unit =
    box c x y w h (h / 2.0) b.Raised b.Control
    withState c (fun () ->
        rr c x y w h (h / 2.0)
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

/// a roll: a disc with spokes that turn
let roll (c: Context2D) (b: Brand) (x: float) (y: float) (r: float) (angle: float) (fillColor: string) : unit =
    circle c x y r
    setFillStyle c fillColor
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

/// a tank with its level; a dashed line across it for a limit
let tank (c: Context2D) (b: Brand) (time: float) (x: float) (y: float) (w: float) (h: float) (level: float) (liquid: string) : unit =
    box c x y w h 6.0 b.Surface b.Control
    withState c (fun () ->
        rr c x y w h 6.0
        clip c
        let top = y + h * (1.0 - clamp 0.0 1.0 level)
        setFillStyle c liquid
        setGlobalAlpha c 0.75
        fillRect c x top w (y + h - top)
        // the surface moves a little
        beginPath c
        moveTo c x top
        for k in 0 .. 12 do
            lineTo c (x + w * float k / 12.0) (top + 2.0 * Math.Sin(time * 3.0 + float k))
        lineTo c (x + w) (y + h)
        lineTo c x (y + h)
        closePath c
        fill c)

let ground (c: Context2D) (b: Brand) : unit =
    setFillStyle c b.Page
    fillRect c 0.0 0.0 width 540.0
    setFillStyle c b.Surface
    fillRect c 0.0 470.0 width 80.0
    setStrokeStyle c b.Line
    setLineWidth c 2.0
    beginPath c
    moveTo c 0.0 470.0
    lineTo c width 470.0
    stroke c
