namespace FSharp.Wasm.Scada.Mining.Hmi

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mimic
open FSharp.Wasm.Scada.ControlRoom

/// The process pictures of the five areas, as on a P&ID: the equipment with its tag, the pipes that carry what the plant makes (with the flow shown as moving dots), the instruments as bubbles in the colour
/// of their alarm, and the controllers of the loops.  Each picture is drawn once in a design space of its own and scaled to the window; every drive and every loop is a control of the page (a click picks it and
/// opens its faceplate at the side).
module Diagrams =

    /// The design space of the picture of an area, in pixels.
    let sizeOf (area: string) : Vec2 =
        match area with
        | Areas.Thickening -> Vec2.create 560.0f 580.0f
        | Areas.Utilities -> Vec2.create 760.0f 470.0f
        | _ -> Vec2.create 760.0f 520.0f

    /// What every part of a picture needs: the interface, the model, and the clock of the moving things.
    type private Ctx = { Ui: Ui<Msg>; M: Model; Phase: float32 }

    /// The box of a piece of equipment in the design space: left, top, width, height.
    type private Box = int * int * int * int

    let private vec ((x, y): int * int) : Vec2 = Vec2.create (float32 x) (float32 y)

    /// A pipe through the points; `flow` (0 to 1) is how much moves in it, and the dots run from the first point to the last.
    let private pipe (c: Ctx) (medium: Medium) (width: int) (flow: float32) (pts: (int * int) list) : Scene =
        Mimic.pipe c.Ui medium (float32 width) flow c.Phase (pts |> List.map vec |> List.toArray)

    /// A small name at a place of the picture.
    let private note (c: Ctx) (x: int) (y: int) (s: string) : Scene = Mimic.label c.Ui (c.Ui.Theme.FontSize - 3.0f) c.Ui.Theme.TextMuted (float32 x) (float32 y) s

    let private picked (c: Ctx) (s: Selection) : bool =
        match c.M.Selected, s with
        | Some(Drive a), Drive b -> a = b
        | Some(Loop a), Loop b -> a = b
        | _ -> false

    /// A symbol that is not a control: a vessel, a heap, a bank of cyclones.
    let private place ((x, y, w, h): Box) (symbol: float32 -> float32 -> Scene) : Scene = shift (float32 x) (float32 y) (symbol (float32 w) (float32 h))

    /// A drive on the picture: its symbol in the box, its tag under it; a click picks it and its faceplate opens.
    let private equip (c: Ctx) (i: int) ((x, y, w, h): Box) (symbol: float32 -> float32 -> Scene) : Scene =
        let d = Drives.all.[i]
        let (fw, fh) = (float32 w, float32 h)
        let said = d.Name + ", " + Mimic.stateName (Look.activity c.M.Plant i)
        shift (float32 x) (float32 y)
            (Group [ Mimic.equipment c.Ui ("pid/" + d.Id) said (picked c (Drive i)) fw fh (fun () -> c.Ui.Send(Select(Drive i))) (symbol fw fh)
                     Mimic.label c.Ui (c.Ui.Theme.FontSize - 3.0f) c.Ui.Theme.TextMuted 0.0f (fh + 5.0f) d.Id ])

    let private bubbleSize : float32 = 34.0f

    /// An instrument bubble at the place; when the instrument is what a loop holds, a click picks the loop.
    let private inst (c: Ctx) (id: string) ((x, y): int * int) : Scene =
        let bubble = Mimic.bubble c.Ui (Look.reading c.M.Plant id) bubbleSize
        match Control.loops |> List.tryFind (fun l -> l.Pv = id) with
        | Some l ->
            let said = (Look.tag id).Description + ", " + Look.text c.M.Plant id
            shift (float32 x) (float32 y) (Mimic.equipment c.Ui ("pid/" + id) said (picked c (Loop l.Name)) bubbleSize bubbleSize (fun () -> c.Ui.Send(Select(Loop l.Name))) bubble)
        | None -> shift (float32 x) (float32 y) bubble

    /// The controller of a loop as a P&ID has it: a box with the tag, the mode and the set point; a click picks the loop.
    let private ctrl (c: Ctx) (name: string) ((x, y): int * int) : Scene =
        let th = c.Ui.Theme
        let l = Control.loop name
        let t = Look.tag l.Pv
        let auto = c.M.Plant.LoopAuto name
        let px = th.FontSize - 3.0f
        let mode = if auto then "AUTO" else "MAN"
        let modeColor = if auto then th.Success else Mimic.amber
        let sp = Look.number t.Decimals (c.M.Plant.LoopSetPoint name) + (if t.Unit = "" then "" else " " + t.Unit)
        let (w, h) = (max 96.0f (Ui.textWidth c.Ui px ("SP " + sp) + 16.0f), 34.0f)
        let face =
            Group [ rectangle { bounds 0.0f 0.0f w h; radius 6.0f; fill th.Surface; stroke modeColor 1.5f }
                    Mimic.label c.Ui px th.Text 8.0f 4.0f (Faceplate.controllerTag l)
                    Mimic.label c.Ui px modeColor (w - 8.0f - Ui.textWidth c.Ui px mode) 4.0f mode
                    Mimic.label c.Ui px th.TextMuted 8.0f 18.0f ("SP " + sp) ]
        let said = Faceplate.controllerTag l + ", " + l.Title + ", " + (if auto then "automatic" else "manual")
        shift (float32 x) (float32 y) (Mimic.equipment c.Ui ("pid/loop/" + name) said (picked c (Loop name)) w h (fun () -> c.Ui.Send(Select(Loop name))) face)

    /// The control valve of a loop, open as far as the loop's output says, with its tag under it.
    let private valveOf (c: Ctx) (name: string) ((x, y): int * int) : Scene =
        let l = Control.loop name
        let size = 12.0f
        shift (float32 x) (float32 y)
            (Group [ Mimic.valve c.Ui (float32 (c.M.Plant.LoopOutput name)) size
                     Mimic.label c.Ui (c.Ui.Theme.FontSize - 3.0f) c.Ui.Theme.TextMuted 0.0f (size + 5.0f) (l.Actuator.Split(' ').[0]) ])

    /// A box of readings of what stands nowhere on the picture (the analysers): a title and a row for each.
    let private panel (c: Ctx) ((x, y, w): int * int * int) (title: string) (rows: (string * string * Tone) list) : Scene =
        let th = c.Ui.Theme
        let h = 32.0f + 18.0f * float32 rows.Length
        let fw = float32 w
        let row (k: int) (name: string, value: string, tone: Tone) = shift 12.0f (28.0f + 18.0f * float32 k) (Look.pair c.Ui (fw - 24.0f) name value tone)
        shift (float32 x) (float32 y)
            (Group [ rectangle { bounds 0.0f 0.0f fw h; radius 8.0f; fill th.Surface; stroke th.Border 1.0f }
                     Mimic.label c.Ui (th.FontSize - 3.0f) th.TextMuted 12.0f 8.0f title
                     Group (List.mapi row rows) ])

    /// A row of a panel: the reading of an instrument under a name.
    let private reading (c: Ctx) (name: string) (id: string) : string * string * Tone = (name, Look.text c.M.Plant id, Look.tone c.M.Plant id)

    let private running (a: Activity) : bool = (a = Activity.Running)

    // ---- the five pictures -------------------------------------------------------------------------------------------------------------------------------------------------

    let private crushing (c: Ctx) : Scene =
        let p = c.M.Plant
        let ui = c.Ui
        let th = ui.Theme
        let act = Look.activity p
        let ore = Look.fraction p "WIT-102"
        let oreColor = Mimic.mediumColor th Medium.Ore
        Group [ pipe c Medium.Ore 10 ore [ (140, 196); (240, 196) ]
                pipe c Medium.Ore 10 ore [ (296, 262); (296, 306) ]
                pipe c Medium.Ore 10 ore [ (600, 314); (600, 372) ]
                pipe c Medium.Ore 10 ore [ (680, 452); (748, 452) ]
                place (20, 40, 120, 112) (fun w h -> Mimic.hopper ui th.Control w h (Look.fraction p "LIT-101") oreColor)
                note c 20 22 "Run-of-mine bin"
                equip c Drives.AF101 (20, 150, 120, 60) (fun w h -> Mimic.feeder ui (act Drives.AF101) w h c.Phase)
                equip c Drives.CR101 (236, 150, 120, 120) (fun w h -> Mimic.crusher ui (act Drives.CR101) w h c.Phase)
                equip c Drives.CV101 (250, 296, 360, 24) (fun w h -> Mimic.conveyor ui (act Drives.CV101) w h c.Phase)
                place (530, 360, 150, 100) (fun w h -> Mimic.pile ui w h (Look.fraction p "LIT-102") oreColor)
                note c 530 470 "Coarse ore stockpile"
                note c 690 432 "To milling"
                inst c "LIT-101" (160, 50)
                inst c "WIT-101" (384, 150)
                inst c "JIT-101" (384, 214)
                inst c "WIT-102" (440, 236)
                inst c "LIT-102" (466, 376)
                ctrl c "af" (440, 440) ]

    let private milling (c: Ctx) : Scene =
        let p = c.M.Plant
        let ui = c.Ui
        let th = ui.Theme
        let act = Look.activity p
        let ore = Look.fraction p "WIT-201"
        let slurry = Look.fraction p "FIT-203"
        let water = Look.fraction p "FIT-202"
        let slurryColor = Mimic.mediumColor th Medium.Slurry
        let pumpFlow (i: int) : float32 = if running (act i) then slurry else 0.0f
        let cycloneState = if running (act Drives.PU201A) || running (act Drives.PU201B) then Activity.Running else Activity.Idle
        Group [ pipe c Medium.Slurry 10 slurry [ (495, 113); (570, 113) ]
                pipe c Medium.Water 6 (Look.fraction p "FIT-201") [ (427, 12); (427, 46) ]
                pipe c Medium.Slurry 10 slurry [ (620, 166); (620, 222) ]
                pipe c Medium.Water 8 water [ (750, 250); (664, 250) ]
                pipe c Medium.Slurry 10 slurry [ (620, 322); (620, 442) ]
                pipe c Medium.Slurry 10 (pumpFlow Drives.PU201A) [ (620, 372); (560, 372) ]
                pipe c Medium.Slurry 10 (pumpFlow Drives.PU201B) [ (620, 442); (560, 442) ]
                pipe c Medium.Slurry 10 (pumpFlow Drives.PU201A) [ (534, 372); (470, 372) ]
                pipe c Medium.Slurry 10 (pumpFlow Drives.PU201B) [ (534, 442); (470, 442); (470, 372) ]
                pipe c Medium.Slurry 10 slurry [ (470, 372); (470, 272); (394, 272) ]
                pipe c Medium.Slurry 8 slurry [ (224, 258); (366, 258) ]
                pipe c Medium.Slurry 10 slurry [ (295, 258); (295, 190); (40, 190) ]
                pipe c Medium.Slurry 8 (slurry * 0.5f) [ (224, 352); (366, 352) ]
                pipe c Medium.Slurry 10 (slurry * 0.5f) [ (295, 352); (295, 394) ]
                place (20, 10, 100, 60) (fun w h -> Mimic.pile ui w h (Look.fraction p "LIT-102") (Mimic.mediumColor th Medium.Ore))
                equip c Drives.RF201 (20, 70, 100, 56) (fun w h -> Mimic.feeder ui (act Drives.RF201) w h c.Phase)
                equip c Drives.CV201 (124, 100, 236, 24) (fun w h -> Mimic.conveyor ui (act Drives.CV201) w h c.Phase)
                equip c Drives.SAG201 (352, 38, 150, 150) (fun w _ -> Mimic.mill ui (act Drives.SAG201) w (Look.fraction p "LIT-201") c.Phase)
                equip c Drives.BM202 (560, 50, 120, 120) (fun w _ -> Mimic.mill ui (act Drives.BM202) w 0.4f c.Phase)
                place (570, 215, 100, 110) (fun w h -> Mimic.vessel ui th.Control w h (Look.fraction p "LIT-203") slurryColor)
                note c 576 330 "Cyclone sump"
                place (200, 260, 190, 90) (fun w h -> Mimic.cyclones ui cycloneState w h 4)
                note c 200 354 "Cyclone bank"
                equip c Drives.PU201A (526, 350, 44, 44) (fun w _ -> Mimic.pump ui (act Drives.PU201A) w c.Phase)
                equip c Drives.PU201B (526, 420, 44, 44) (fun w _ -> Mimic.pump ui (act Drives.PU201B) w c.Phase)
                valveOf c "dens" (700, 244)
                note c 676 228 "Dilution water"
                note c 304 380 "Underflow to ball mill"
                note c 50 172 "Overflow to flotation"
                note c 436 18 "Mill water"
                inst c "WIT-201" (230, 40)
                inst c "FIT-201" (360, 2)
                inst c "JIT-201" (508, 140)
                inst c "LIT-201" (430, 200)
                inst c "JIT-202" (700, 60)
                inst c "LIT-203" (700, 170)
                inst c "DIT-201" (700, 282)
                inst c "FIT-202" (700, 352)
                inst c "AIT-201" (110, 200)
                inst c "PIT-201" (418, 296)
                inst c "FIT-203" (418, 392)
                ctrl c "rf" (20, 134)
                ctrl c "pump" (350, 456)
                ctrl c "dens" (590, 462) ]

    let private flotation (c: Ctx) : Scene =
        let p = c.M.Plant
        let ui = c.Ui
        let th = ui.Theme
        let act = Look.activity p
        let cells = act Drives.BL301
        let feed = if running (act Drives.PU301) then 0.6f else 0.0f
        let conc = Look.fraction p "WIT-301"
        let air = if running cells then Look.fraction p "FIT-301" else 0.0f
        let slurryColor = Mimic.mediumColor th Medium.Slurry
        let cell (x: int) = place (x, 150, 90, 110) (fun w h -> Mimic.cell ui cells w h c.Phase)
        Group [ pipe c Medium.Slurry 10 feed [ (2, 215); (50, 215) ]
                pipe c Medium.Reagent 5 (if running (act Drives.AG301) then 0.5f else 0.0f) [ (140, 126); (140, 204) ]
                pipe c Medium.Slurry 10 feed [ (160, 322); (214, 322) ]
                pipe c Medium.Slurry 10 feed [ (222, 298); (222, 235); (270, 235) ]
                pipe c Medium.Slurry 10 feed [ (350, 235); (380, 235) ]
                pipe c Medium.Concentrate 8 conc [ (335, 152); (335, 118); (512, 118); (512, 235); (538, 235) ]
                pipe c Medium.Concentrate 8 conc [ (445, 152); (445, 118) ]
                pipe c Medium.Slurry 10 feed [ (620, 235); (648, 235) ]
                pipe c Medium.Concentrate 8 conc [ (600, 152); (600, 100); (752, 100) ]
                pipe c Medium.Concentrate 8 conc [ (710, 152); (710, 100) ]
                pipe c Medium.Tailings 10 feed [ (437, 258); (437, 440); (752, 440) ]
                pipe c Medium.Tailings 8 (feed * 0.4f) [ (685, 258); (685, 345); (560, 345) ]
                pipe c Medium.Air 5 air [ (248, 40); (692, 40) ]
                pipe c Medium.Air 5 air [ (307, 40); (307, 152) ]
                pipe c Medium.Air 5 air [ (417, 40); (417, 152) ]
                pipe c Medium.Air 5 air [ (575, 40); (575, 152) ]
                pipe c Medium.Air 5 air [ (685, 40); (685, 152) ]
                place (40, 200, 120, 140) (fun w h -> Mimic.vessel ui th.Control w h (Look.fraction p "LIT-301") slurryColor)
                shift 99.0f 170.0f (Mimic.block 0.0f 0.0f 3.0f 120.0f (Mimic.stateColor th (act Drives.AG301)))
                shift 80.0f 288.0f (Mimic.block 0.0f 0.0f 40.0f 3.0f (Mimic.stateColor th (act Drives.AG301)))
                equip c Drives.AG301 (87, 150, 26, 26) (fun w _ -> Mimic.motor ui (act Drives.AG301) (w * 0.5f))
                equip c Drives.PU301 (200, 300, 44, 44) (fun w _ -> Mimic.pump ui (act Drives.PU301) w c.Phase)
                equip c Drives.BL301 (200, 16, 48, 48) (fun w _ -> Mimic.pump ui cells w c.Phase)
                cell 262
                cell 372
                cell 530
                cell 640
                note c 268 264 "Rougher 1"
                note c 378 264 "Rougher 2"
                note c 536 264 "Cleaner 1"
                note c 646 264 "Cleaner 2"
                valveOf c "rough" (480, 434)
                valveOf c "clean" (620, 339)
                note c 4 184 "From milling"
                note c 112 110 "Collector"
                note c 590 82 "Concentrate to thickening"
                note c 634 424 "Tailings to thickening"
                note c 446 352 "Cleaner tails to rougher feed"
                note c 40 344 "Conditioning tank"
                inst c "LIT-301" (172, 206)
                inst c "FIT-301" (330, 50)
                inst c "LIT-302" (466, 160)
                inst c "LIT-303" (596, 270)
                ctrl c "cond" (252, 308)
                ctrl c "rough" (524, 452)
                ctrl c "clean" (560, 372)
                panel c (20, 380, 250) "Analysers" [ reading c "Feed grade" "AIT-301"; reading c "Concentrate grade" "AIT-302"; reading c "Tailings grade" "AIT-303"; reading c "Recovery" "AIT-304"; reading c "Concentrate" "WIT-301" ] ]

    let private thickening (c: Ctx) : Scene =
        let p = c.M.Plant
        let ui = c.Ui
        let th = ui.Theme
        let act = Look.activity p
        let on (i: int) : float32 = if running (act i) then 0.6f else 0.0f
        let pumped (i: int) : float32 = if running (act i) then 0.8f else 0.0f
        Group [ pipe c Medium.Concentrate 10 (on Drives.TH401) [ (2, 108); (160, 108) ]
                pipe c Medium.Reagent 5 (on Drives.TH401) [ (112, 54); (112, 108) ]
                pipe c Medium.Water 6 (on Drives.TH401) [ (342, 92); (480, 92) ]
                pipe c Medium.Concentrate 10 (pumped Drives.PU401) [ (250, 184); (250, 228) ]
                pipe c Medium.Concentrate 10 (pumped Drives.PU401) [ (274, 250); (480, 250) ]
                pipe c Medium.Tailings 10 (on Drives.TH402) [ (2, 404); (140, 404) ]
                pipe c Medium.Reagent 5 (on Drives.TH402) [ (112, 350); (112, 404) ]
                pipe c Medium.Water 6 (on Drives.TH402) [ (362, 360); (480, 360) ]
                pipe c Medium.Tailings 10 (pumped Drives.PU402) [ (250, 468); (250, 502) ]
                pipe c Medium.Tailings 10 (pumped Drives.PU402) [ (274, 524); (480, 524) ]
                equip c Drives.TH401 (150, 76, 200, 110) (fun w h -> Mimic.thickener ui (act Drives.TH401) w h (Look.fraction p "LIT-401") c.Phase)
                equip c Drives.PU401 (228, 228, 44, 44) (fun w _ -> Mimic.pump ui (act Drives.PU401) w c.Phase)
                equip c Drives.TH402 (130, 340, 240, 130) (fun w h -> Mimic.thickener ui (act Drives.TH402) w h (Look.fraction p "LIT-402") c.Phase)
                equip c Drives.PU402 (228, 502, 44, 44) (fun w _ -> Mimic.pump ui (act Drives.PU402) w c.Phase)
                place (238, 48, 26, 26) (fun w _ -> Mimic.motor ui (act Drives.TH401) (w * 0.5f))
                place (238, 310, 26, 26) (fun w _ -> Mimic.motor ui (act Drives.TH402) (w * 0.5f))
                note c 4 118 "Concentrate from flotation"
                note c 72 36 "Flocculant"
                note c 4 414 "Tailings from flotation"
                note c 72 332 "Flocculant"
                note c 400 74 "Overflow to process water"
                note c 400 342 "Overflow to process water"
                note c 400 232 "Concentrate to shipping"
                note c 400 506 "Tailings to storage"
                inst c "LIT-401" (362, 112)
                inst c "TIT-401" (290, 28)
                inst c "DIT-401" (176, 208)
                inst c "LIT-402" (392, 374)
                inst c "TIT-402" (290, 292)
                inst c "DIT-402" (176, 492)
                ctrl c "bc" (352, 190)
                ctrl c "bt" (400, 460) ]

    let private utilities (c: Ctx) : Scene =
        let p = c.M.Plant
        let ui = c.Ui
        let th = ui.Theme
        let act = Look.activity p
        let wet = if running (act Drives.WP501) then 0.7f else 0.0f
        let air = if running (act Drives.CP501) then 0.6f else 0.0f
        let drop (x: int) (label: string) =
            Group [ pipe c Medium.Water 6 wet [ (x, 174); (x, 236) ]
                    Mimic.labelCentered ui (th.FontSize - 3.0f) th.TextMuted (float32 x) 242.0f label ]
        Group [ pipe c Medium.Water 8 (float32 (p.LoopOutput "wm")) [ (2, 190); (62, 190) ]
                pipe c Medium.Water 10 wet [ (208, 176); (262, 176) ]
                pipe c Medium.Water 10 wet [ (308, 174); (740, 174) ]
                drop 480 "Mill and sump"
                drop 580 "Flotation"
                drop 680 "Thickeners"
                pipe c Medium.Air 8 air [ (116, 358); (192, 358) ]
                pipe c Medium.Air 8 air [ (254, 358); (740, 358) ]
                place (60, 50, 150, 160) (fun w h -> Mimic.vessel ui th.Control w h (Look.fraction p "LIT-501") (Mimic.mediumColor th Medium.Water))
                note c 60 32 "Process water tank"
                valveOf c "wm" (20, 184)
                note c 4 160 "Make-up water"
                equip c Drives.WP501 (260, 150, 48, 48) (fun w _ -> Mimic.pump ui (act Drives.WP501) w c.Phase)
                equip c Drives.CP501 (60, 330, 56, 56) (fun w _ -> Mimic.pump ui (act Drives.CP501) w c.Phase)
                place (192, 300, 64, 120) (fun w h -> Mimic.vessel ui th.Control w h (Look.fraction p "PIT-502") (Mimic.mediumColor th Medium.Air))
                note c 192 424 "Air receiver"
                note c 640 340 "Plant air"
                inst c "LIT-501" (222, 56)
                inst c "PIT-501" (366, 112)
                inst c "PIT-502" (340, 300)
                ctrl c "wm" (40, 222)
                panel c (480, 380, 260) "Power"
                    [ reading c "Plant power" "JIT-501"
                      "Specific energy", sprintf "%.1f kWh/t" p.Kpi.KwhPerT, Tone.Normal
                      "Drives running", sprintf "%d of %d" (Drives.all |> Array.mapi (fun i _ -> i) |> Array.filter (fun i -> running (act i)) |> Array.length) Drives.count, Tone.Normal ] ]

    let private picture (c: Ctx) (area: string) : Scene =
        match area with
        | Areas.Crushing -> crushing c
        | Areas.Milling -> milling c
        | Areas.Flotation -> flotation c
        | Areas.Thickening -> thickening c
        | _ -> utilities c

    /// What flows in the pictures of an area: the key to the colours of its pipes.
    let private mediaOf (area: string) : Medium list =
        match area with
        | Areas.Crushing -> [ Medium.Ore ]
        | Areas.Milling -> [ Medium.Ore; Medium.Slurry; Medium.Water ]
        | Areas.Flotation -> [ Medium.Slurry; Medium.Reagent; Medium.Concentrate; Medium.Tailings; Medium.Air ]
        | Areas.Thickening -> [ Medium.Concentrate; Medium.Tailings; Medium.Reagent; Medium.Water ]
        | _ -> [ Medium.Water; Medium.Air ]

    /// The key as a row of dots with their names, `w` wide at most, from its right edge.
    let private legend (ui: Ui<Msg>) (area: string) (w: float32) : Scene =
        let th = ui.Theme
        let px = th.FontSize - 3.0f
        let items = mediaOf area |> List.map (fun m -> m, Mimic.mediumName m)
        let itemW (name: string) = Ui.textWidth ui px name + 24.0f
        let total = items |> List.sumBy (fun (_, n) -> itemW n)
        let place1 (x: float32, acc: Scene list) (m: Medium, name: string) =
            (x + itemW name, Group [ Mimic.disc (x + 4.0f) 7.0f 4.0f (Mimic.mediumColor th m)
                                     Mimic.label ui px th.TextMuted (x + 14.0f) 1.0f name ] :: acc)
        shift (w - total - 14.0f) 11.0f (Group (items |> List.fold place1 (0.0f, []) |> snd))

    /// What an operator can do for a whole area: acknowledge its alarms, reset the trips, stop it, start it.  The id, the title, the variant, whether it is on offer, and what it does.
    let private actions (ui: Ui<Msg>) (m: Model) (area: string) : (string * string * Button.Variant * bool * (unit -> unit)) list =
        let p = m.Plant
        let g = Control.groupOfArea area
        let state = Look.areaGroup p area
        let counts = Alarms.countArea area p.Alarms
        let startable = not p.EmergencyStopped && (match state with GroupState.Stopped | GroupState.Waiting -> true | _ -> false)
        let stoppable = (match state with GroupState.Stopped -> false | _ -> true)
        [ "area/ack", "Acknowledge", Button.Secondary, counts.Unacknowledged > 0, (fun () -> ui.Send(Cmd(AcknowledgeArea area)))
          "area/reset", "Reset trips", Button.Secondary, (match state with GroupState.Tripped -> true | _ -> false), (fun () -> ui.Send(Cmd ResetTrips))
          "area/stop", "Stop area", Button.Secondary, stoppable, (fun () -> ui.Send(Cmd(StopGroup g.Name)))
          "area/start", "Start area", Button.Primary, startable, (fun () -> ui.Send(Cmd(StartGroup g.Name))) ]

    /// The name of the area and what it is doing.
    let private heading (ui: Ui<Msg>) (m: Model) (area: string) : Scene list =
        let th = ui.Theme
        let titlePx = th.FontSize + 6.0f
        [ Mimic.label ui titlePx th.Text 0.0f 4.0f area
          shift (Ui.textWidth ui titlePx area + 14.0f) 6.0f (Look.pill ui (Look.groupChip (Look.areaGroup m.Plant area))) ]

    /// The strip over the picture: the area, what it is doing, and the buttons for the whole area.
    let private strip (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) : Scene =
        let place1 (right: float32, acc: Scene list) (id: string, title: string, variant: Button.Variant, enabled: bool, act: unit -> unit) =
            let bw = Look.buttonWidth ui title
            (right - bw - 8.0f, shift (right - bw) 0.0f (Look.button ui id title variant enabled act) :: acc)
        let buttons = actions ui m area |> List.fold place1 (w, []) |> snd
        Group (heading ui m area @ [ Group buttons ])

    /// The strip of a phone: the heading over the buttons two by two (the start first), as wide as `w` allows.
    let private phoneStrip (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) : float32 * Scene =
        let half = (w - 8.0f) * 0.5f
        let rowH = ui.Theme.ControlHeight
        let gap = max 8.0f (ui.Theme.Target - rowH)
        let button (k: int) (id: string, title: string, variant: Button.Variant, enabled: bool, act: unit -> unit) =
            shift (float32 (k % 2) * (half + 8.0f)) (36.0f + float32 (k / 2) * (rowH + gap))
                (Button.view ui id { Button.make title act with Variant = variant; Disabled = not enabled; Width = ValueSome half })
        36.0f + 2.0f * rowH + gap, Group (heading ui m area @ (actions ui m area |> List.rev |> List.mapi button))

    /// The key of the picture as rows of dots with their names, the rows as many as `w` pixels need: the height and the scene.
    let private phoneLegend (ui: Ui<Msg>) (area: string) (w: float32) : float32 * Scene =
        let th = ui.Theme
        let px = th.FontSize - 3.0f
        let place1 (x: float32, y: float32, acc: Scene list) (m: Medium) =
            let name = Mimic.mediumName m
            let iw = Ui.textWidth ui px name + 24.0f
            let (x', y') = if x > 0.0f && x + iw > w then (0.0f, y + 20.0f) else (x, y)
            (x' + iw, y', shift x' y' (Group [ Mimic.disc 4.0f 7.0f 4.0f (Mimic.mediumColor th m); Mimic.label ui px th.TextMuted 14.0f 1.0f name ]) :: acc)
        let (_, y, scenes) = mediaOf area |> List.fold place1 (0.0f, 0.0f, [])
        y + 16.0f, Group scenes

    /// The page of a phone, `w` wide, as a column: the strip, the equipment of the area (or the faceplate of what is picked), and the picture, scaled to the width, with its key.
    let narrow (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) : float32 * Scene =
        let inner = w - 2.0f * Page.pad
        let design = sizeOf area
        let roomW = inner - 8.0f
        let roomH = design.Y * roomW / design.X
        let pictureH = 34.0f + roomH + 6.0f
        let c = { Ui = ui; M = m; Phase = ui.Time * 0.001f }
        let (stripH, stripScene) = phoneStrip ui m area inner
        let (legendH, legendScene) = phoneLegend ui area (inner - 28.0f)
        let picture = Look.card ui inner pictureH "Process picture" (shift 4.0f 0.0f (Look.fit (Vec2.create roomW roomH) design (picture c area)))
        Page.stack 12.0f
            [ stripH, stripScene
              Faceplate.phoneView ui m area inner
              pictureH, picture
              legendH, shift 14.0f 0.0f legendScene ]

    let private wide (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) (h: float32) : Scene =
        let pad = 16.0f
        let gutter = 12.0f
        let stripH = 40.0f
        let top = pad + stripH + gutter
        let bodyH = max 240.0f (h - top - pad)
        let pictureW = w - 2.0f * pad - gutter - Faceplate.width
        let design = sizeOf area
        let room = Vec2.create (pictureW - 8.0f) (bodyH - 34.0f - 6.0f)
        let c = { Ui = ui; M = m; Phase = ui.Time * 0.001f }
        Group [ shift pad pad (strip ui m area (w - 2.0f * pad))
                shift pad top
                    (Group [ Look.card ui pictureW bodyH "Process picture" (shift 4.0f 0.0f (Look.fit room design (picture c area)))
                             legend ui area pictureW ])
                shift (w - pad - Faceplate.width) top (Faceplate.view ui m area bodyH) ]

    /// The least height that the wide page is drawn for; in a lower window it scrolls.
    let private wideMinHeight : float32 = 16.0f + 40.0f + 12.0f + 240.0f + 16.0f

    /// The page of an area: the picture with the faceplate beside it, or on a phone the column; in a window lower than the wide layout it scrolls.
    let view (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) (h: float32) : Scene =
        Page.responsive ui "page" m.PageScroll (fun v -> ui.Send(PageScrolled v)) w h wideMinHeight (wide ui m area w) (fun () -> narrow ui m area w)
