namespace FSharp.Wasm.Scada.Mining.Hmi

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Charts
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mimic
open FSharp.Wasm.Scada.ControlRoom

/// The first screen of the control room, the one that stays up on the wall: the figures that a shift looks at first, the plant as one flow from the ore to the concentrate and the tailings (every area with
/// what it is doing, three of its readings and the alarms that wait in it; a click opens its page), the utilities, the alarms that matter now, and the buttons for the whole plant.
module Overview =

    let private blockW : float32 = 182.0f
    let private blockH : float32 = 176.0f
    let private gap : float32 = 38.0f
    let private margin : float32 = 14.0f

    let private blockX (k: int) : float32 = margin + float32 k * (blockW + gap)

    /// What a phone gets in place of the picture: the same blocks one under the other, with a pipe between them.
    let private tileH : float32 = 100.0f
    let private pipeH : float32 = 26.0f
    let private utilitiesGridH : float32 = 112.0f
    let private controlH : float32 = 230.0f
    /// The alarm rows that the card of a phone shows.
    let private summaryRows : int = 4

    /// The two pipes that leave the flotation: the concentrate above and the tailings below.
    let private concentrateY : float32 = 58.0f
    let private tailingsY : float32 = 112.0f

    let private stages : string list = [ Areas.Crushing; Areas.Milling; Areas.Flotation; Areas.Thickening ]

    /// What an area shows of itself: the name of a reading and the instrument that gives it.
    let private readingsOf (area: string) : (string * string) list =
        match area with
        | Areas.Crushing -> [ "Throughput", "WIT-101"; "Crusher power", "JIT-101"; "Stockpile", "LIT-102" ]
        | Areas.Milling -> [ "SAG power", "JIT-201"; "SAG load", "LIT-201"; "Product P80", "AIT-201" ]
        | Areas.Flotation -> [ "Recovery", "AIT-304"; "Conc. grade", "AIT-302"; "Tails grade", "AIT-303" ]
        | Areas.Thickening -> [ "Conc. bed", "LIT-401"; "Tails bed", "LIT-402"; "Tails torque", "TIT-402" ]
        | _ -> [ "Water tank", "LIT-501"; "Header", "PIT-501"; "Plant air", "PIT-502" ]

    /// The symbol that stands for an area in its block: the machine that does what the area is for, in the state of that machine.
    let private symbol (ui: Ui<Msg>) (p: Plant) (area: string) (phase: float32) : float32 * Scene =
        match area with
        | Areas.Crushing -> 64.0f, Mimic.crusher ui (Look.activity p Drives.CR101) 64.0f 62.0f phase
        | Areas.Milling -> 64.0f, Mimic.mill ui (Look.activity p Drives.SAG201) 64.0f (Look.fraction p "LIT-201") phase
        | Areas.Flotation -> 92.0f, Mimic.cell ui (Look.activity p Drives.BL301) 92.0f 60.0f phase
        | _ -> 82.0f, Mimic.thickener ui (Look.activity p Drives.TH402) 82.0f 62.0f (Look.fraction p "LIT-402") phase

    /// An area as a block of the flow, `blockW` wide.
    let private block (ui: Ui<Msg>) (m: Model) (area: string) (phase: float32) (blockW: float32) : Scene =
        let p = m.Plant
        let th = ui.Theme
        let g = Look.areaGroup p area
        let chip = Look.groupChip g
        let counts = Alarms.countArea area p.Alarms
        let (symbolW, picture) = symbol ui p area phase
        let (pillScene, pillW) = Shell.pill ui chip
        let readings =
            readingsOf area
            |> List.mapi (fun k (name, id) -> shift 14.0f (114.0f + float32 k * 20.0f) (Look.pair ui (blockW - 28.0f) name (Look.text p id) (Look.tone p id)))
        let face =
            Group [ rectangle { bounds 0.0f 0.0f blockW blockH; radius 10.0f; fill th.Surface; stroke (Mimic.stateColor th (Look.groupActivity g)) 2.0f }
                    Mimic.label ui th.FontSize th.Text 14.0f 12.0f area
                    shift (blockW - pillW - 10.0f) 9.0f pillScene
                    shift ((blockW - symbolW) * 0.5f) 40.0f picture
                    Group readings ]
        let said = area + ", " + chip.Text + (match counts.Unacknowledged with 0 -> "" | 1 -> ", 1 alarm waiting" | n -> ", " + string n + " alarms waiting")
        let badge =
            match Look.countBadge counts with
            | Some b -> shift (blockW - 24.0f) -9.0f (Look.badge ui b)
            | None -> Empty
        Group [ Mimic.equipment ui ("overview/" + area) said false blockW blockH (fun () -> ui.Send(Go area)) face
                badge ]

    /// What the plant ships and what it throws away, at the end of the flow.
    let private terminal (ui: Ui<Msg>) (x: float32) (y: float32) (width: float32) (title: string) (figure: string) (c: Color) : Scene =
        let th = ui.Theme
        Group [ rectangle { bounds x y width 56.0f; radius 8.0f; fill th.Surface; stroke (Color.withAlpha 0.8f c) 1.5f }
                Mimic.label ui (th.FontSize - 3.0f) th.TextMuted (x + 10.0f) (y + 9.0f) title
                Mimic.label ui (th.FontSize - 1.0f) th.Text (x + 10.0f) (y + 28.0f) figure ]

    /// The utilities as a band under the blocks: the water, the air and the power that the area pages go into.  `cell` says where the reading `k` is, `h` is the height of the band.
    let private utilities (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) (cell: int -> Vec2) : Scene =
        let p = m.Plant
        let th = ui.Theme
        let g = Look.areaGroup p Areas.Utilities
        let chip = Look.groupChip g
        let (pillScene, _) = Shell.pill ui chip
        let items = [ "Process water", "LIT-501"; "Water header", "PIT-501"; "Plant air", "PIT-502"; "Plant power", "JIT-501" ]
        let cells =
            items
            |> List.mapi (fun k (name, id) ->
                let at = cell k
                shift at.X at.Y
                    (Group [ Mimic.label ui (th.FontSize - 3.0f) th.TextMuted 0.0f 0.0f name
                             Mimic.label ui (th.FontSize - 1.0f) (Mimic.ink th (Look.tone p id)) 0.0f 14.0f (Look.text p id) ]))
        let counts = Alarms.countArea Areas.Utilities p.Alarms
        let face =
            Group [ rectangle { bounds 0.0f 0.0f w h; radius 10.0f; fill th.Surface; stroke (Mimic.stateColor th (Look.groupActivity g)) 2.0f }
                    Mimic.label ui th.FontSize th.Text 14.0f 14.0f Areas.Utilities
                    shift 100.0f 10.0f pillScene
                    Group cells ]
        let badge = match Look.countBadge counts with Some b -> shift (w - 24.0f) -9.0f (Look.badge ui b) | None -> Empty
        Group [ Mimic.equipment ui ("overview/" + Areas.Utilities) (Areas.Utilities + ", " + chip.Text) false w h (fun () -> ui.Send(Go Areas.Utilities)) face
                badge ]

    /// The band under the four blocks of the wide page: the four readings in a row.
    let private utilitiesRow (ui: Ui<Msg>) (m: Model) : Scene =
        let w = blockX 3 + blockW - margin
        let itemW = (w - 190.0f) / 4.0f
        utilities ui m w 44.0f (fun k -> Vec2.create (180.0f + float32 k * itemW) 8.0f)

    /// The band of a phone: the four readings two by two under the name.
    let private utilitiesGrid (ui: Ui<Msg>) (m: Model) (w: float32) : Scene =
        let colW = (w - 28.0f) * 0.5f
        utilities ui m w utilitiesGridH (fun k -> Vec2.create (14.0f + float32 (k % 2) * colW) (44.0f + float32 (k / 2) * 34.0f))

    /// How full each of the pipes of the flow is, 0 to 1: the ore, the slurry, the concentrate and the tailings.
    let private flows (p: Plant) : float32 * float32 * float32 * float32 =
        let flowOf (id: string) (rated: float) : float32 = float32 (max 0.0 (min 1.0 (Look.value p id / rated)))
        let slurry = flowOf "FIT-203" 3000.0
        let concentrate = flowOf "WIT-301" 40.0
        flowOf "WIT-201" 1000.0, slurry, concentrate, max 0.0f (slurry - concentrate * 0.1f)

    /// The plant as one picture, in its own design space.
    let private flow (ui: Ui<Msg>) (m: Model) (phase: float32) : Scene =
        let p = m.Plant
        let th = ui.Theme
        let (ore, slurry, concentrate, tails) = flows p
        let y0 = 72.0f
        let pipe (medium: Medium) (flowValue: float32) (fromX: float32) (toX: float32) (y: float32) =
            Mimic.pipe ui medium 8.0f flowValue phase [| Vec2.create (fromX - 4.0f) y; Vec2.create (toX + 4.0f) y |]
        let right (k: int) = blockX k + blockW
        let terminalX = right 3 + gap
        let k = p.Kpi
        Group [ pipe Medium.Ore ore (right 0) (blockX 1) y0
                pipe Medium.Slurry slurry (right 1) (blockX 2) y0
                pipe Medium.Concentrate concentrate (right 2) (blockX 3) concentrateY
                pipe Medium.Tailings tails (right 2) (blockX 3) tailingsY
                pipe Medium.Concentrate concentrate (right 3) terminalX concentrateY
                pipe Medium.Tailings tails (right 3) terminalX tailingsY
                Group [ for a in stages -> shift (blockX (List.findIndex ((=) a) stages)) 0.0f (block ui m a phase blockW) ]
                terminal ui terminalX 30.0f 100.0f "Concentrate" (sprintf "%.0f t shipped" k.ShippedT) (Mimic.mediumColor th Medium.Concentrate)
                terminal ui terminalX 92.0f 100.0f "Tailings" (sprintf "%.0f t stored" p.Field.Tailed) (Mimic.mediumColor th Medium.Tailings)
                shift margin (blockH + 14.0f) (utilitiesRow ui m) ]

    let private flowSize : Vec2 = Vec2.create (blockX 3 + blockW + gap + 100.0f + margin) (blockH + 14.0f + 44.0f + 6.0f)

    /// The key figures: a card each, with the shape of the last hour behind the number, `cols` to a row (0: all in one row).
    let private figures (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) (cols: int) : Scene =
        let p = m.Plant
        let k = p.Kpi
        let ct = Mimic.chartTheme ui.Theme
        let history (id: string) : float32[] = p.Trend (Points.index id)
        let limit (id: string) (low: bool) : string =
            let t = Look.tag id
            match (if low then t.Limits.Low else t.Limits.High) with
            | Some v -> sprintf "alarm %s %.0f" (if low then "<" else ">") v
            | None -> ""
        let availability = 100.0 * k.Availability
        let running = p.Field.Drives |> Array.filter (fun d -> d.Cmd)
        // the unit goes into the title and the figure stands alone: a big number with its unit behind it does not fit the card
        let figure (title: string) (id: string) (change: string) =
            let t = Look.tag id
            (if t.Unit = "" then title else title + ", " + t.Unit), Look.number t.Decimals (Look.value p id), change, Look.tone p id, history id
        let tiles =
            [ figure "Throughput" "WIT-201" (sprintf "%.0f t milled" (1000.0 * k.MilledKt))
              figure "Concentrate" "WIT-301" (sprintf "%.0f t shipped" k.ShippedT)
              figure "Recovery" "AIT-304" (limit "AIT-304" true)
              figure "Conc. grade" "AIT-302" (limit "AIT-302" true)
              figure "Plant power" "JIT-501" (sprintf "%.1f kWh/t" k.KwhPerT)
              "Availability, %", sprintf "%.0f" availability, sprintf "%d of %d run" (running |> Array.filter (fun d -> not d.Tripped) |> Array.length) running.Length,
              (if availability >= 90.0 then Tone.Normal elif availability >= 70.0 then Tone.Warning else Tone.Alarm), [||] ]
        let gap = 12.0f
        let cols = if cols <= 0 then tiles.Length else cols
        let tw = (w - float32 (cols - 1) * gap) / float32 cols
        Group [ for n in 0 .. tiles.Length - 1 ->
                    let (name, value, change, tone, hist) = tiles.[n]
                    shift (float32 (n % cols) * (tw + gap)) (float32 (n / cols) * (h + gap)) (Instruments.kpi ct ("kpi/" + name) tw h name value change tone hist) ]

    /// What the alarm card shows while no alarm is active: the shape of the last hour of three instruments.
    let private quiet (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let p = m.Plant
        let th = ui.Theme
        let items = [ "Throughput", "WIT-201"; "SAG power", "JIT-201"; "Recovery", "AIT-304" ]
        let gap = 16.0f
        let cw = (w - 28.0f - gap * float32 (items.Length - 1)) / float32 items.Length
        let sh = max 20.0f (h - 74.0f)
        let column (k: int) (name: string, id: string) =
            let c = Mimic.ink th (Look.tone p id)
            shift (14.0f + float32 k * (cw + gap)) 28.0f
                (Group [ Mimic.label ui (th.FontSize - 3.0f) th.TextMuted 0.0f 0.0f name
                         Mimic.label ui (th.FontSize - 1.0f) c 0.0f 14.0f (Look.text p id)
                         shift 0.0f 38.0f (Instruments.sparkline cw sh c (p.Trend (Points.index id))) ])
        Group [ Mimic.label ui (th.FontSize - 2.0f) th.TextMuted 14.0f 2.0f "No alarm is active. The last hour of the plant:"
                Group (List.mapi column items) ]

    /// The buttons for the whole plant, and what it is doing as a whole.
    let private control (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let p = m.Plant
        let th = ui.Theme
        let cw = w - 28.0f
        let half = (cw - 10.0f) * 0.5f
        let send c = fun () -> ui.Send(Cmd c)
        let wide (id: string) (title: string) (variant: Button.Variant) (act: unit -> unit) =
            Button.view ui id { Button.make title act with Variant = variant; Width = ValueSome cw }
        let side (id: string) (title: string) (variant: Button.Variant) (enabled: bool) (act: unit -> unit) =
            Button.view ui id { Button.make title act with Variant = variant; Disabled = not enabled; Width = ValueSome half }
        let stopped = p.EmergencyStopped
        let k = p.Kpi
        let body =
            Look.column 10.0f
                [ 24.0f, Group [ Look.pill ui (Look.plantChip p)
                                 Mimic.label ui (th.FontSize - 2.0f) th.TextMuted (Ui.textWidth ui (th.FontSize - 2.0f) (Look.plantChip p).Text + 36.0f) 3.0f ("plant time " + Look.clock p.Time) ]
                  34.0f, Group [ side "plant/start" "Start plant" Button.Primary (not stopped) (send StartPlant)
                                 shift (half + 10.0f) 0.0f (side "plant/stop" "Stop plant" Button.Secondary true (send StopPlant)) ]
                  34.0f, (if stopped then wide "plant/release" "Release emergency stop" Button.Secondary (send (EmergencyStop false))
                          else wide "plant/estop" "Emergency stop" Button.Danger (send (EmergencyStop true)))
                  34.0f, wide "plant/reset" "Reset trips" Button.Secondary (send ResetTrips)
                  14.0f, Look.pair ui cw "Plant power" (sprintf "%.1f MW" k.PowerMw) Tone.Normal ]
        Look.card ui w h "Plant control" (shift 14.0f 2.0f body)

    let private wide (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let pad = 16.0f
        let gutter = 12.0f
        let figuresH = 112.0f
        let flowH = 34.0f + flowSize.Y + 10.0f
        let lowerY = pad + figuresH + gutter + flowH + gutter
        let lowerH = max 120.0f (h - lowerY - pad)
        let controlW = 320.0f
        let phase = ui.Time * 0.001f
        let flowRoom = Vec2.create (w - 2.0f * pad - 8.0f) (flowSize.Y + 4.0f)
        Group [ shift pad pad (figures ui m (w - 2.0f * pad) figuresH 0)
                shift pad (pad + figuresH + gutter) (Look.card ui (w - 2.0f * pad) flowH "Concentrator" (shift 4.0f 0.0f (Look.fit flowRoom flowSize (flow ui m phase))))
                shift pad lowerY (AlarmPage.summary ui m (w - 2.0f * pad - gutter - controlW) lowerH (quiet ui m))
                shift (w - pad - controlW) lowerY (control ui m controlW lowerH) ]

    /// The least height that the wide page is drawn for: the rows above the lower cards, and the lower cards at their least.  In a lower window the page scrolls.
    let private wideMinHeight : float32 = 16.0f + 112.0f + 12.0f + (34.0f + flowSize.Y + 10.0f) + 12.0f + 120.0f + 16.0f

    /// The flow as a column, `w` wide: the four areas one under the other with a pipe between them, and the two ends side by side at the foot.
    let private flowColumn (ui: Ui<Msg>) (m: Model) (phase: float32) (w: float32) : Scene =
        let th = ui.Theme
        let (ore, slurry, concentrate, tails) = flows m.Plant
        let y (k: int) = 22.0f + float32 k * (blockH + pipeH)
        // the pipe under the block k, at x
        let down (medium: Medium) (flowValue: float32) (x: float32) (k: int) =
            Mimic.pipe ui medium 8.0f flowValue phase [| Vec2.create x (y k + blockH - 4.0f); Vec2.create x (y k + blockH + pipeH + 4.0f) |]
        let end' = (w - 10.0f) * 0.5f
        Group [ Mimic.label ui (th.FontSize - 2.0f) th.TextMuted 2.0f 2.0f "Concentrator"
                down Medium.Ore ore (w * 0.5f) 0
                down Medium.Slurry slurry (w * 0.5f) 1
                down Medium.Concentrate concentrate (w * 0.3f) 2
                down Medium.Tailings tails (w * 0.7f) 2
                down Medium.Concentrate concentrate (end' * 0.5f) 3
                down Medium.Tailings tails (end' + 10.0f + end' * 0.5f) 3
                Group [ for k, a in List.indexed stages -> shift 0.0f (y k) (block ui m a phase w) ]
                terminal ui 0.0f (y 4) end' "Concentrate" (sprintf "%.0f t shipped" m.Plant.Kpi.ShippedT) (Mimic.mediumColor th Medium.Concentrate)
                terminal ui (end' + 10.0f) (y 4) end' "Tailings" (sprintf "%.0f t stored" m.Plant.Field.Tailed) (Mimic.mediumColor th Medium.Tailings) ]

    let private flowColumnHeight : float32 = 22.0f + 4.0f * (blockH + pipeH) + 56.0f

    /// The page of a phone, `w` wide, as a column: the figures two by two, the flow of the plant down the page, the utilities, the alarms that matter now, and the buttons for the whole plant.  The height that it needs and the scene.
    let narrow (ui: Ui<Msg>) (m: Model) (w: float32) : float32 * Scene =
        let inner = w - 2.0f * Page.pad
        let phase = ui.Time * 0.001f
        let figuresH = 3.0f * tileH + 2.0f * 12.0f
        let summaryH = 34.0f + 16.0f + float32 summaryRows * AlarmBoard.phoneHeight false
        Page.stack 12.0f
            [ figuresH, figures ui m inner tileH 2
              flowColumnHeight, flowColumn ui m phase inner
              utilitiesGridH, utilitiesGrid ui m inner
              summaryH, AlarmPage.phoneSummary ui m inner summaryH (quiet ui m)
              controlH, control ui m inner controlH ]

    /// The first page: the wide layout, or on a phone the column; in a window lower than the wide layout it scrolls.
    let view (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        Page.responsive ui "page" m.PageScroll (fun v -> ui.Send(PageScrolled v)) w h wideMinHeight (wide ui m w) (fun () -> narrow ui m w)
