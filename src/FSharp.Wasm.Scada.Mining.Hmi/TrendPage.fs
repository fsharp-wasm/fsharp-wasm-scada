namespace FSharp.Wasm.Scada.Mining.Hmi

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Plot
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mimic
open FSharp.Wasm.Scada.ControlRoom

/// The trends: the last hour of the instruments that belong together, one chart for a group (the throughput, the mills, the flotation, the thickeners, the utilities).  The history is the ring that the plant keeps
/// (a sample every five seconds of its time); the chart is `FSharp.Graphics.Plot`, with a value axis at each side for what has another unit, the alarm limits of the first series as lines, a legend whose entries
/// switch a series off, and a card under the pointer with the values at that time.
module TrendPage =

    /// An instrument in a chart: which one, what the legend calls it, and whether it is read at the right-hand axis.
    type private Trace = { Pt: string; Label: string; Right: bool }

    let private trace (pt: string) (label: string) (right: bool) : Trace = { Pt = pt; Label = label; Right = right }

    /// The groups: the id (what `Model.Trend` holds), the title of the tab, and the instruments.
    let private groups : (string * string * Trace list) list =
        [ "throughput", "Throughput", [ trace "WIT-101" "Crusher" false; trace "WIT-201" "SAG feed" false; trace "LIT-102" "Stockpile" true ]
          "mills", "Mills", [ trace "JIT-201" "SAG power" false; trace "JIT-202" "Ball mill power" false; trace "LIT-201" "SAG load" true; trace "DIT-201" "Cyclone density" true ]
          "flotation", "Flotation", [ trace "AIT-304" "Recovery" false; trace "AIT-302" "Concentrate grade" false; trace "AIT-303" "Tailings grade" true ]
          "thickeners", "Thickeners", [ trace "LIT-401" "Concentrate bed" false; trace "LIT-402" "Tailings bed" false; trace "TIT-401" "Concentrate torque" true; trace "TIT-402" "Tailings torque" true ]
          "utilities", "Utilities", [ trace "PIT-501" "Water header" false; trace "PIT-502" "Plant air" false; trace "LIT-501" "Water tank" true ] ]

    let private tracesOf (id: string) : Trace list =
        match groups |> List.tryFind (fun (g, _, _) -> g = id) with
        | Some(_, _, ts) -> ts
        | None -> (match groups with (_, _, ts) :: _ -> ts | [] -> [])

    /// The history of an instrument for a chart: minutes before now across, the value up.
    let private history (p: Plant) (t: Trace) : float[] * float[] =
        let ys = p.Trend(Points.index t.Pt) |> Array.map float
        let step = p.SampleSeconds / 60.0
        (Array.init ys.Length (fun k -> -(float (ys.Length - 1 - k)) * step), ys)

    let private unitOf (ts: Trace list) (right: bool) : string =
        match ts |> List.tryFind (fun t -> t.Right = right) with
        | Some t -> (Look.tag t.Pt).Unit
        | None -> ""

    /// The chart as a spec: a line for every trace, in the colours of the legend; the alarm limits of the first one as lines across.
    let private specOf (p: Plant) (palette: Color[]) (ts: Trace list) : Spec =
        let line (acc: Spec) (k: int, t: Trace) : Spec =
            let (xs, ys) = history p t
            let colored = acc |> Plot.lineXY t.Label xs ys |> Plot.color palette.[k % palette.Length] |> Plot.width 2.0f
            if t.Right then colored |> Plot.onSecondary else colored
        let limits =
            match ts |> List.tryFind (fun t -> not t.Right) with
            | Some t ->
                let lim = (Look.tag t.Pt).Limits
                [ yield! lim.HighHigh |> Option.map (fun v -> HLine(v, "high high", hex 0xEF4444)) |> Option.toList
                  yield! lim.High |> Option.map (fun v -> HLine(v, "high", hex 0xF59E0B)) |> Option.toList
                  yield! lim.Low |> Option.map (fun v -> HLine(v, "low", hex 0xF59E0B)) |> Option.toList
                  yield! lim.LowLow |> Option.map (fun v -> HLine(v, "low low", hex 0xEF4444)) |> Option.toList ]
            | None -> []
        let spec = ts |> List.mapi (fun k t -> (k, t)) |> List.fold line Plot.create
        let withLimits = limits |> List.fold (fun s a -> Plot.annotate a s) spec
        withLimits
        |> Plot.legend NoLegend
        |> Plot.motion Motion.none
        |> Plot.xAxis (fun a -> { a with Title = "minutes before now"; Min = Some -60.0; Max = Some 0.0 })
        |> Plot.yAxis (fun a -> { a with Title = unitOf ts false })
        |> Plot.y2Axis (fun a -> { a with Title = unitOf ts true })

    /// An entry of the legend: its colour, its name and the reading now; a click shows or hides the series.
    let private chip (ui: Ui<Msg>) (name: string) (color: Color) (value: string) (on: bool) : float32 * Scene =
        let th = ui.Theme
        let px = th.FontSize - 2.0f
        let h = 26.0f
        let w = Ui.textWidth ui px name + Ui.textWidth ui px value + 52.0f
        let id = "trend/series/" + name
        let top = (h - px * 1.2f) * 0.5f
        let face =
            Group [ rectangle { bounds 0.0f 0.0f w h; radius 13.0f; fill (if Ui.isHover ui id then th.SurfaceRaised else Color.Transparent); stroke th.Border 1.0f }
                    (if on then Mimic.disc 14.0f (h * 0.5f) 5.0f color else Mimic.ring 14.0f (h * 0.5f) 5.0f Color.Transparent color 1.5f)
                    Mimic.label ui px (if on then th.Text else th.TextMuted) 26.0f top name
                    Mimic.label ui px th.TextMuted (w - 12.0f - Ui.textWidth ui px value) top value
                    Ui.focusRing ui id w h 13.0f ]
        let toggle () = ui.Send(Toggle name)
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> toggle () | _ -> ()
        (w, Ui.semantic ui id Role.Button ((if on then "Hide " else "Show ") + name) (fun s -> { s with Selected = on }) act (Ui.interactive ui id toggle (Ui.reach ui w h face)))

    /// The legend, as many rows as the entries need for `w` pixels: the height and the scene.
    let private legend (ui: Ui<Msg>) (m: Model) (palette: Color[]) (ts: Trace list) (w: float32) : float32 * Scene =
        // a row is as high as the target of a finger, so that the entries of two rows do not hit each other
        let row = max 26.0f ui.Theme.Target
        let step = max 32.0f ui.Theme.Target
        let place (x: float32, y: float32, acc: Scene list) (k: int, t: Trace) =
            let (cw, scene) = chip ui t.Label palette.[k % palette.Length] (Look.text m.Plant t.Pt) (not (List.contains t.Label m.Hidden))
            let (x', y') = if x > 0.0f && x + cw > w then (0.0f, y + step) else (x, y)
            (x' + cw + 8.0f, y', shift x' (y' + (row - 26.0f) * 0.5f) scene :: acc)
        let (_, y, scenes) = ts |> List.mapi (fun k t -> (k, t)) |> List.fold place (0.0f, 0.0f, [])
        (y + row, Group scenes)

    /// The chart in the room, with the pointer on it: the pointer that comes back is local to the chart.
    let private chart (ui: Ui<Msg>) (m: Model) (spec: Spec) (w: float32) (h: float32) : Scene =
        let view = { View.make w h (Mimic.chartTheme ui.Theme) with Hidden = List.toArray m.Hidden }
        let plan = Plot.plan view spec
        let scene = Plot.scene plan plan.Target m.Pointer
        Reactive(
            (fun e ->
                match e with
                | PointerMove p -> ui.Send(Pointer(Some p)); true
                | PointerLeave _ -> ui.Send(Pointer None); true
                | _ -> false),
            scene)

    /// What an alarm limit says, in a few words: `low 8, high 82`.
    let private limitText (t: Tag) : string =
        let part (name: string) (v: float option) = match v with Some x -> [ sprintf "%s %s" name (Look.number t.Decimals x) ] | None -> []
        let parts = part "low low" t.Limits.LowLow @ part "low" t.Limits.Low @ part "high" t.Limits.High @ part "high high" t.Limits.HighHigh
        if parts.IsEmpty then "no alarm limits" else String.Join(", ", parts)

    /// The readings of the group now, with what its alarms are set to.
    let private readings (ui: Ui<Msg>) (m: Model) (ts: Trace list) (w: float32) (h: float32) : Scene =
        let p = m.Plant
        let th = ui.Theme
        let cw = w - 28.0f
        let one (t: Trace) =
            let tag = Look.tag t.Pt
            (50.0f, Group [ Look.pair ui cw t.Label (Look.text p t.Pt) (Look.tone p t.Pt)
                            Mimic.label ui (th.FontSize - 3.0f) th.TextMuted 0.0f 17.0f (t.Pt + "  ·  " + limitText tag) ])
        Look.card ui w h "Now" (shift 14.0f 2.0f (Look.column 6.0f (ts |> List.map one)))

    let private wide (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let pad = 16.0f
        let gutter = 12.0f
        let side = Faceplate.width
        let ts = tracesOf m.Trend
        let palette = (Mimic.chartTheme ui.Theme).Palette
        let tabs =
            Tabs.view ui "trend/group" (Tabs.make [ for (id, title, _) in groups -> { Id = id; Title = title; Closable = false } ] m.Trend (fun id -> ui.Send(Trend id)))
        let top = pad + Tabs.height ui + 14.0f
        let cardW = w - 2.0f * pad - gutter - side
        let cardH = max 240.0f (h - top - pad)
        let inner = cardW - 28.0f
        let (legendH, legendScene) = legend ui m palette ts inner
        let chartH = max 120.0f (cardH - 34.0f - legendH - 24.0f)
        let title = sprintf "The last hour of the plant, a sample every %.0f s" m.Plant.SampleSeconds
        let body =
            Group [ shift 14.0f 0.0f legendScene
                    shift 14.0f (legendH + 10.0f) (chart ui m (specOf m.Plant palette ts) inner chartH) ]
        Group [ shift pad pad tabs
                shift pad top (Look.card ui cardW cardH title body)
                shift (w - pad - side) top (readings ui m ts side cardH) ]

    /// The page of a phone, `w` wide, as a column: the choice of the group, the chart with its legend, and the readings now.  The height that it needs and the scene.
    let narrow (ui: Ui<Msg>) (m: Model) (w: float32) : float32 * Scene =
        let inner = w - 2.0f * Page.pad
        let ts = tracesOf m.Trend
        let palette = (Mimic.chartTheme ui.Theme).Palette
        let (chipsH, chips) = Page.chips ui "trend/group" [ for (id, title, _) in groups -> id, title ] m.Trend (fun id -> ui.Send(Trend id)) inner
        let room = inner - 28.0f
        let (legendH, legendScene) = legend ui m palette ts room
        let chartH = 260.0f
        let cardH = 34.0f + legendH + 10.0f + chartH + 14.0f
        let title = sprintf "The last hour, a sample every %.0f s" m.Plant.SampleSeconds
        let body =
            Group [ shift 14.0f 0.0f legendScene
                    shift 14.0f (legendH + 10.0f) (chart ui m (specOf m.Plant palette ts) room chartH) ]
        let readingsH = 34.0f + 2.0f + Look.columnHeight 6.0f [ for _ in ts -> 50.0f, Empty ] + 14.0f
        Page.stack 12.0f
            [ chipsH, chips
              cardH, Look.card ui inner cardH title body
              readingsH, readings ui m ts inner readingsH ]

    /// The page: the chart with the readings beside it, or on a phone the column; in a window lower than the wide layout it scrolls.
    let view (ui: Ui<Msg>) (m: Model) (_page: string) (w: float32) (h: float32) : Scene =
        let least = 16.0f + Tabs.height ui + 14.0f + 240.0f + 16.0f
        Page.responsive ui "page" m.PageScroll (fun v -> ui.Send(PageScrolled v)) w h least (wide ui m w) (fun () -> narrow ui m w)
