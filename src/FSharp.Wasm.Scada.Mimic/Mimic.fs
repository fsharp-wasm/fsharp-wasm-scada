namespace FSharp.Wasm.Scada.Mimic

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui

/// How an instrument reads (normal, warning, alarm, not trusted): the chart library's, so that one word means one thing across the gauges and the pictures.
type Tone = FSharp.Graphics.Charts.Tone

/// What a piece of equipment is doing, as the colour of its outline says it.
type Activity =
    | Idle
    | Starting
    | Running
    | Stopping
    | Tripped

/// What a pipe carries: the colour of the flow in it.
type Medium =
    | Ore
    | Slurry
    | Water
    | Air
    | Reagent
    | Concentrate
    | Tailings

/// The symbols of a process picture, as scenes.  Every symbol is drawn from its own origin in a box of the size it is given; `phase` (seconds, any origin) moves what moves (a belt, a mill, a flow) and
/// is the page's clock: a stopped machine stands still whatever the clock does.  Light, not colour: a part is a flat colour of the theme with white laid over it at a low alpha, so that it holds in any theme.
module Mimic =

    let amber : Color = hex 0xF59E0B

    /// The colours of a chart (gauge, level, sparkline, plot) from the colours of the toolkit's theme, so that a page has one look whichever library draws a part of it.
    let chartTheme (th: Theme) : FSharp.Graphics.Charts.Theme =
        { Font = th.Font; Background = th.Background; Plot = th.Surface; Grid = Color.withAlpha 0.16f th.TextMuted; Axis = th.Border
          Text = th.Text; Muted = th.TextMuted
          Palette = [| th.Indicator; th.Success; amber; hex 0xA78BFA; hex 0xEC4899; hex 0x06B6D4 |]
          Up = th.Success; Down = th.Danger; Tip = th.SurfaceRaised; TextPx = th.FontSize - 2.0f }

    let isDark (th: Theme) : bool = int th.Background.R + int th.Background.G + int th.Background.B < 384

    /// The colour of a number or a word that is in the colour of its tone: readable on the surface (4.5 : 1) in the dark theme and in the light one.
    let ink (th: Theme) (t: Tone) : Color =
        match t with
        | Tone.Normal -> th.Text
        | Tone.Warning -> if isDark th then hex 0xFCD34D else hex 0x92400E
        | Tone.Alarm -> if isDark th then hex 0xFCA5A5 else hex 0xB91C1C
        | Tone.Fault -> th.TextMuted

    /// The outline colour of a state.
    let stateColor (th: Theme) (s: Activity) : Color =
        match s with
        | Idle -> th.Control
        | Starting | Stopping -> amber
        | Running -> th.Success
        | Tripped -> th.Danger

    /// What the state is called, for assistive technology (a colour is never the only thing that says it).
    let stateName (s: Activity) : string =
        match s with
        | Idle -> "stopped"
        | Starting -> "starting"
        | Running -> "running"
        | Stopping -> "stopping"
        | Tripped -> "tripped"

    let mediumColor (th: Theme) (m: Medium) : Color =
        match m with
        | Ore -> hex 0xD6A25C
        | Slurry -> hex 0xB08968
        | Water -> th.Indicator
        | Air -> hex 0xCBD5E1
        | Reagent -> hex 0xA78BFA
        | Concentrate -> hex 0x22D3EE
        | Tailings -> hex 0x8B5E3C

    let mediumName (m: Medium) : string =
        match m with
        | Ore -> "ore"
        | Slurry -> "slurry"
        | Water -> "water"
        | Air -> "air"
        | Reagent -> "reagent"
        | Concentrate -> "concentrate"
        | Tailings -> "tailings"

    // ---- parts -----------------------------------------------------------------------------------------------------------------------------------------------------

    let private light : Color = Color.withAlpha 0.07f Color.White
    let private shade : Color = Color.withAlpha 0.18f Color.Black

    /// A rectangle of one colour.
    let block (x: float32) (y: float32) (w: float32) (h: float32) (c: Color) : Scene = rectangle { bounds x y w h; fill c }

    /// A rounded rectangle with an outline.
    let plate (x: float32) (y: float32) (w: float32) (h: float32) (r: float32) (face: Color) (edge: Color) : Scene =
        Group [ rectangle { bounds x y w h; radius r; fill face; stroke edge 2.0f }
                rectangle { bounds (x + 2.0f) (y + 2.0f) (w - 4.0f) (h * 0.42f); radius (max 1.0f (r - 2.0f)); fill light } ]

    let disc (cx: float32) (cy: float32) (r: float32) (face: Color) : Scene = circle { at cx cy; radius r; fill face }

    let ring (cx: float32) (cy: float32) (r: float32) (face: Color) (edge: Color) (width: float32) : Scene =
        circle { at cx cy; radius r; fill face; stroke edge width }

    /// A polygon with an outline.
    let poly (pts: Vec2[]) (face: Color) (edge: Color) : Scene =
        if pts.Length < 3 then Empty else Shape(Path(PolygonSdf pts, Solid face, Some(Stroke.solid edge 2.0f), None))

    let private pt (x: float32) (y: float32) : Vec2 = Vec2.create x y

    /// A line of text, its top left at (x, y).
    let label (ui: Ui<'m>) (px: float32) (c: Color) (x: float32) (y: float32) (s: string) : Scene =
        shift x y (Text(s, Ui.textStyle ui px c))

    /// A line of text centred on x.
    let labelCentered (ui: Ui<'m>) (px: float32) (c: Color) (x: float32) (y: float32) (s: string) : Scene =
        label ui px c (x - Ui.textWidth ui px s * 0.5f) y s

    /// Text broken at the spaces into lines of at most `w` pixels, one under the other.
    let wrapped (ui: Ui<'m>) (px: float32) (c: Color) (w: float32) (s: string) : Scene =
        let (finished, last) =
            s.Split ' '
            |> Array.fold (fun (lines: string list, current: string) word ->
                let next = if current = "" then word else current + " " + word
                if current <> "" && Ui.textWidth ui px next > w then (current :: lines, word) else (lines, next)) ([], "")
        let lines = List.rev (if last = "" then finished else last :: finished)
        Group [ for k in 0 .. lines.Length - 1 -> label ui px c 0.0f (float32 k * px * 1.35f) lines.[k] ]

    /// A label under or over a symbol: a small name.
    let tag (ui: Ui<'m>) (c: Color) (x: float32) (y: float32) (s: string) : Scene = labelCentered ui (ui.Theme.FontSize - 3.0f) c x y s

    /// 0 to 1 across the repetition of a cycle of `period` seconds.
    let private cycle (phase: float32) (period: float32) : float32 =
        let q = phase / period
        q - MathF.Floor q

    // ---- symbols ---------------------------------------------------------------------------------------------------------------------------------------------------

    /// A motor: a circle with its M.
    let motor (ui: Ui<'m>) (s: Activity) (r: float32) : Scene =
        let th = ui.Theme
        Group [ ring r r r th.SurfaceRaised (stateColor th s) 2.0f
                labelCentered ui (r * 1.1f) th.Text r (r - r * 0.62f) "M" ]

    /// A pump (centrifugal): the casing, the impeller turning while it runs, the discharge up.
    let pump (ui: Ui<'m>) (s: Activity) (size: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let r = size * 0.5f
        let turn = if s = Running || s = Starting then 360.0f * cycle phase 1.2f else 0.0f
        let blade (a: float32) =
            let rad = (a + turn) * MathF.PI / 180.0f
            poly [| pt r r; pt (r + r * 0.7f * MathF.Cos rad) (r + r * 0.7f * MathF.Sin rad); pt (r + r * 0.55f * MathF.Cos (rad + 0.55f)) (r + r * 0.55f * MathF.Sin (rad + 0.55f)) |] (stateColor th s) (stateColor th s)
        Group [ block (r - 5.0f) -6.0f 10.0f (r - 2.0f) (stateColor th s)
                ring r r (r - 1.0f) th.SurfaceRaised (stateColor th s) 2.5f
                Group [ for k in 0 .. 2 -> blade (float32 k * 120.0f) ]
                disc r r 3.0f (stateColor th s) ]

    /// A conveyor belt of `w` by `h`: a belt between two drums, with the chevrons that show it moving.
    let conveyor (ui: Ui<'m>) (s: Activity) (w: float32) (h: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let moving = s = Running || s = Starting
        let spacing = 18.0f
        let n = int ((w - h) / spacing)
        let offset = if moving then cycle phase 0.9f * spacing else 0.0f
        let chevron (k: int) =
            let x = h * 0.5f + float32 k * spacing + offset
            if x > w - h * 0.5f - 6.0f then Empty
            else poly [| pt x (h * 0.28f); pt (x + 6.0f) (h * 0.5f); pt x (h * 0.72f) |] (Color.withAlpha 0.55f c) (Color.withAlpha 0.0f c)
        Group [ plate 0.0f 0.0f w h (h * 0.5f) th.SurfaceRaised c
                Group [ for k in 0 .. n -> chevron k ]
                ring (h * 0.5f) (h * 0.5f) (h * 0.32f) th.Surface c 2.0f
                ring (w - h * 0.5f) (h * 0.5f) (h * 0.32f) th.Surface c 2.0f ]

    /// A feeder under a hopper: the bin above, the pan below it that shakes while it runs.
    let feeder (ui: Ui<'m>) (s: Activity) (w: float32) (h: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let shake = if s = Running then MathF.Sin (phase * 22.0f) * 1.2f else 0.0f
        Group [ poly [| pt 0.0f 0.0f; pt w 0.0f; pt (w * 0.78f) (h * 0.62f); pt (w * 0.22f) (h * 0.62f) |] th.SurfaceRaised c
                shift shake 0.0f (plate (w * 0.1f) (h * 0.68f) (w * 0.8f) (h * 0.3f) 3.0f th.SurfaceRaised c) ]

    /// A crusher (a jaw or a cone): the shell, and the mantle that gyrates a little while it runs.
    let crusher (ui: Ui<'m>) (s: Activity) (w: float32) (h: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let wobble = if s = Running then MathF.Sin (phase * 14.0f) * 2.0f else 0.0f
        Group [ poly [| pt 0.0f 0.0f; pt w 0.0f; pt (w * 0.82f) (h * 0.72f); pt (w * 0.62f) h; pt (w * 0.38f) h; pt (w * 0.18f) (h * 0.72f) |] th.SurfaceRaised c
                poly [| pt (w * 0.26f + wobble) (h * 0.12f); pt (w * 0.74f + wobble) (h * 0.12f); pt (w * 0.58f - wobble) (h * 0.66f); pt (w * 0.42f - wobble) (h * 0.66f) |] (Color.withAlpha 0.5f c) c ]

    /// A tumbling mill seen from its end: the shell with its liner studs turning while it runs, the charge in the lower part (`charge` 0 to 1 of the volume).
    let mill (ui: Ui<'m>) (s: Activity) (size: float32) (charge: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let r = size * 0.5f
        let turn = if s = Running || s = Starting then 360.0f * cycle phase 4.0f else 0.0f
        let level = 1.0f - 2.0f * (max 0.0f (min 1.0f charge))
        // the charge: the circle's part below the line y = level * r
        let yline = level * r
        let half = if abs yline >= r then 0.0f else MathF.Sqrt (r * r - yline * yline)
        let a0 = MathF.Atan2 (yline, half)
        let a1 = MathF.PI - a0
        let chord = Array.init 25 (fun k ->
            let ang = a0 + (a1 - a0) * (float32 k / 24.0f)
            pt (r + (r - 5.0f) * MathF.Cos ang) (r + (r - 5.0f) * MathF.Sin ang))
        let stud (k: int) =
            let a = (float32 k * 30.0f + turn) * MathF.PI / 180.0f
            disc (r + (r - 3.0f) * MathF.Cos a) (r + (r - 3.0f) * MathF.Sin a) 2.6f c
        Group [ ring r r r th.SurfaceRaised c 3.0f
                (if charge > 0.01f then poly chord (Color.withAlpha 0.55f (hex 0xD6A25C)) (Color.withAlpha 0.0f c) else Empty)
                Group [ for k in 0 .. 11 -> stud k ]
                disc r r (r * 0.14f) c ]

    /// A bank of hydrocyclones: a row of cones, the overflow up and the underflow down.
    let cyclones (ui: Ui<'m>) (s: Activity) (w: float32) (h: float32) (count: int) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let pitch = w / float32 count
        let cone (k: int) =
            let x = float32 k * pitch + pitch * 0.12f
            let cw = pitch * 0.76f
            Group [ block (x + cw * 0.28f) 0.0f (cw * 0.44f) (h * 0.2f) th.SurfaceRaised
                    poly [| pt x (h * 0.2f); pt (x + cw) (h * 0.2f); pt (x + cw * 0.58f) h; pt (x + cw * 0.42f) h |] th.SurfaceRaised c ]
        Group [ Group [ for k in 0 .. count - 1 -> cone k ] ]

    /// A vessel (a sump, a tank, a bin): the wall, the contents up to `level` (0 to 1), and the line of the level.
    let vessel (ui: Ui<'m>) (c: Color) (w: float32) (h: float32) (level: float32) (contents: Color) : Scene =
        let th = ui.Theme
        let lv = max 0.0f (min 1.0f level)
        let fillH = (h - 4.0f) * lv
        Group [ rectangle { bounds 0.0f 0.0f w h; radius 4.0f; fill th.Surface; stroke c 2.0f }
                (if fillH > 0.5f then rectangle { bounds 2.0f (h - 2.0f - fillH) (w - 4.0f) fillH; radii 0.0f 0.0f 3.0f 3.0f; fill (Color.withAlpha 0.7f contents) } else Empty)
                (if fillH > 0.5f then block 2.0f (h - 2.0f - fillH) (w - 4.0f) 2.0f contents else Empty)
                block 2.0f 2.0f (w - 4.0f) (h * 0.12f) light ]

    /// A stockpile or a bin that is wider at the top: a trapezoid with its contents.
    let hopper (ui: Ui<'m>) (c: Color) (w: float32) (h: float32) (level: float32) (contents: Color) : Scene =
        let th = ui.Theme
        let lv = max 0.0f (min 1.0f level)
        let inset = w * 0.18f
        let yTop = h * (1.0f - lv)
        let xl = inset * (yTop / h)
        Group [ poly [| pt 0.0f 0.0f; pt w 0.0f; pt (w - inset) h; pt inset h |] th.Surface c
                (if lv > 0.02f then poly [| pt xl yTop; pt (w - xl) yTop; pt (w - inset + 2.0f) (h - 2.0f); pt (inset - 2.0f) (h - 2.0f) |] (Color.withAlpha 0.7f contents) (Color.withAlpha 0.0f contents) else Empty) ]

    /// A stockpile: a heap as high as `level` (0 to 1) of the box `w` by `h`, on its ground line.
    let pile (ui: Ui<'m>) (w: float32) (h: float32) (level: float32) (contents: Color) : Scene =
        let th = ui.Theme
        let lv = max 0.04f (min 1.0f level)
        let top = h * (1.0f - lv)
        let flat = w * 0.14f * lv
        Group [ block 0.0f (h - 3.0f) w 3.0f th.Control
                poly [| pt 2.0f (h - 3.0f); pt (w * 0.5f - flat) top; pt (w * 0.5f + flat) top; pt (w - 2.0f) (h - 3.0f) |] (Color.withAlpha 0.75f contents) (Color.withAlpha 0.9f contents) ]

    /// A thickener seen from the side: the tank, the cone, the bed of settled solids (`bed` 0 to 1 of its height) and the rake arm that turns while it runs.
    let thickener (ui: Ui<'m>) (s: Activity) (w: float32) (h: float32) (bed: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let wall = h * 0.58f
        let bedTop = h - (h - wall + wall * 0.8f) * (max 0.0f (min 1.0f bed))
        let sweep = if s = Running then MathF.Sin (phase * 1.3f) else 0.0f
        let armHalf = w * 0.42f * (0.55f + 0.45f * MathF.Abs sweep)
        Group [ poly [| pt 0.0f (h * 0.08f); pt w (h * 0.08f); pt w wall; pt (w * 0.56f) h; pt (w * 0.44f) h; pt 0.0f wall |] th.Surface c
                poly [| pt 2.0f (min bedTop wall + 0.0f); pt (w - 2.0f) (min bedTop wall + 0.0f); pt w wall; pt (w * 0.56f) h; pt (w * 0.44f) h; pt 0.0f wall |] (Color.withAlpha 0.6f (hex 0x8B5E3C)) (Color.withAlpha 0.0f c)
                block (w * 0.5f - 2.0f) 0.0f 4.0f (h * 0.7f) c
                block (w * 0.5f - armHalf) (h * 0.66f) (armHalf * 2.0f) 3.0f c ]

    /// A flotation cell: the tank, the pulp, the froth on it with bubbles that rise while the cell runs, the mechanism over it.
    let cell (ui: Ui<'m>) (s: Activity) (w: float32) (h: float32) (phase: float32) : Scene =
        let th = ui.Theme
        let c = stateColor th s
        let frothH = h * 0.22f
        let bubble (k: int) =
            let u = cycle (phase * 0.5f + float32 k * 0.37f) 1.0f
            let x = w * (0.12f + 0.76f * (float32 ((k * 7) % 11) / 10.0f))
            let y = (h - 4.0f) - u * (h - frothH - 8.0f)
            disc x y (1.6f + float32 (k % 3)) (Color.withAlpha (0.55f * (1.0f - u)) Color.White)
        Group [ rectangle { bounds 0.0f (h * 0.14f) w (h * 0.86f); radius 3.0f; fill th.Surface; stroke c 2.0f }
                rectangle { bounds 2.0f (h * 0.16f) (w - 4.0f) frothH; radius 3.0f; fill (Color.withAlpha 0.8f (hex 0xE2E8F0)) }
                rectangle { bounds 2.0f (h * 0.16f + frothH) (w - 4.0f) (h * 0.84f - frothH - 2.0f); radius 2.0f; fill (Color.withAlpha 0.5f (hex 0x8B5E3C)) }
                (if s = Running then Group [ for k in 0 .. 7 -> bubble k ] else Empty)
                block (w * 0.5f - 2.0f) 0.0f 4.0f (h * 0.5f) c
                disc (w * 0.5f) (h * 0.5f) 5.0f c ]

    /// A control valve: the bowtie, filled as far as it is open (0 to 1).
    let valve (ui: Ui<'m>) (opening: float32) (size: float32) : Scene =
        let th = ui.Theme
        let o = max 0.0f (min 1.0f opening)
        let face = Color.lerp th.Surface th.Success o
        let edge = if o > 0.02f then th.Success else th.Control
        Group [ poly [| pt 0.0f 0.0f; pt size (size * 0.5f); pt 0.0f size |] face edge
                poly [| pt (size * 2.0f) 0.0f; pt size (size * 0.5f); pt (size * 2.0f) size |] face edge
                block (size - 1.5f) -6.0f 3.0f 8.0f edge
                disc size -6.0f 4.0f edge ]

    // ---- pipes -----------------------------------------------------------------------------------------------------------------------------------------------------

    let private segmentLength (a: Vec2) (b: Vec2) : float32 = Vec2.len (Vec2.sub b a)

    /// The point at distance `d` along a polyline.
    let private along (pts: Vec2[]) (d: float32) : Vec2 =
        let mutable rest = d
        let mutable at = pts.[pts.Length - 1]
        let mutable found = false
        for k in 0 .. pts.Length - 2 do
            if not found then
                let len = segmentLength pts.[k] pts.[k + 1]
                if rest <= len then
                    let t = if len <= 0.0f then 0.0f else rest / len
                    at <- pt (pts.[k].X + (pts.[k + 1].X - pts.[k].X) * t) (pts.[k].Y + (pts.[k + 1].Y - pts.[k].Y) * t)
                    found <- true
                else rest <- rest - len
        at

    /// A pipe through the points, `width` thick, in the colour of what it carries; while `flow` (0 to 1) is above nothing, dots run along it from the first point to the last, faster as the flow is more.
    let pipe (ui: Ui<'m>) (m: Medium) (width: float32) (flow: float32) (phase: float32) (pts: Vec2[]) : Scene =
        let th = ui.Theme
        let c = mediumColor th m
        let body = Color.withAlpha 0.28f c
        let half = width * 0.5f
        let seg (k: int) =
            let a = pts.[k]
            let b = pts.[k + 1]
            let len = segmentLength a b
            if len <= 0.0f then Empty
            else
                let nx = -(b.Y - a.Y) / len * half
                let ny = (b.X - a.X) / len * half
                poly [| pt (a.X + nx) (a.Y + ny); pt (b.X + nx) (b.Y + ny); pt (b.X - nx) (b.Y - ny); pt (a.X - nx) (a.Y - ny) |] body (Color.withAlpha 0.9f c)
        let total = Seq.fold (fun acc k -> acc + segmentLength pts.[k] pts.[k + 1]) 0.0f (seq { 0 .. pts.Length - 2 })
        let spacing = 14.0f
        let n = int (total / spacing)
        let speed = 0.4f + flow
        let dots =
            if flow <= 0.01f || total <= 0.0f then Empty
            else
                let shift0 = cycle (phase * speed) 1.0f * spacing
                Group [ for k in 0 .. n ->
                            let d = float32 k * spacing + shift0
                            if d > total then Empty
                            else
                                let p = along pts d
                                disc p.X p.Y (max 1.4f (half * 0.55f)) (Color.withAlpha 0.95f c) ]
        Group [ Group [ for k in 0 .. pts.Length - 2 -> seg k ]
                Group [ for k in 1 .. pts.Length - 2 -> disc pts.[k].X pts.[k].Y half body ]
                dots ]

    // ---- instruments -----------------------------------------------------------------------------------------------------------------------------------------------

    /// What an alarm looks like on an instrument: the tone of its bubble.
    type Reading = { Tag: string; Value: string; Tone: Tone }

    /// An instrument bubble, as on a P&ID: a circle with the tag in it and the reading under it, in the colour of the alarm; a bad reading says a dash.  `size` is the diameter.
    let bubble (ui: Ui<'m>) (r: Reading) (size: float32) : Scene =
        let th = ui.Theme
        let edge =
            match r.Tone with
            | Tone.Normal -> th.Control
            | Tone.Warning -> amber
            | Tone.Alarm -> th.Danger
            | Tone.Fault -> th.TextMuted
        let px = max 9.0f (size * 0.27f)
        // as on a P&ID: the function of the instrument over its loop number (`LIT` over `102`)
        let parts = r.Tag.Split '-'
        let (fn, num) = if parts.Length >= 2 then (parts.[0], parts.[1]) else (r.Tag, "")
        Group [ ring (size * 0.5f) (size * 0.5f) (size * 0.5f) th.Surface edge 2.0f
                labelCentered ui px th.TextMuted (size * 0.5f) (size * 0.5f - px * 1.12f) fn
                labelCentered ui px th.TextMuted (size * 0.5f) (size * 0.5f - px * 0.02f) num
                labelCentered ui (px + 1.0f) (ink th r.Tone) (size * 0.5f) (size + 2.0f) r.Value ]

    /// A key figure: a name, the number large, its unit.
    let figure (ui: Ui<'m>) (name: string) (value: string) (unit: string) : Scene =
        let th = ui.Theme
        Group [ label ui (th.FontSize - 3.0f) th.TextMuted 0.0f 0.0f name
                label ui (th.FontSize + 8.0f) th.Text 0.0f 16.0f value
                label ui (th.FontSize - 3.0f) th.TextMuted (Ui.textWidth ui (th.FontSize + 8.0f) value + 6.0f) 25.0f unit ]

    // ---- equipment: a symbol that can be clicked --------------------------------------------------------------------------------------------------------------------

    /// A symbol that is a control of the page: it takes the pointer and the keyboard, is named for assistive technology (`name`, which says what it is doing too), and wears a ring when it has the focus or the
    /// pointer.  Its hit area is the box `w` by `h`.
    let equipment (ui: Ui<'m>) (id: string) (name: string) (selected: bool) (w: float32) (h: float32) (onClick: unit -> unit) (symbol: Scene) : Scene =
        let th = ui.Theme
        let hot = Ui.isHover ui id
        let halo =
            if selected then rectangle { bounds -4.0f -4.0f (w + 8.0f) (h + 8.0f); radius 8.0f; stroke th.Indicator 2.0f }
            elif hot then rectangle { bounds -3.0f -3.0f (w + 6.0f) (h + 6.0f); radius 8.0f; stroke (Color.withAlpha 0.7f th.Control) 1.5f }
            else Empty
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> onClick () | _ -> ()
        Ui.semantic ui id Role.Button name (fun s -> { s with Selected = selected }) act
            (Ui.interactive ui id onClick
                (Group [ rectangle { bounds -4.0f -4.0f (w + 8.0f) (h + 8.0f); fill Color.Transparent }
                         halo
                         symbol
                         Ui.focusRing ui id w h 6.0f ]))
