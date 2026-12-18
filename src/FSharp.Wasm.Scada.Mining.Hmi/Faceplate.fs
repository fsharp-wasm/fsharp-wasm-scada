namespace FSharp.Wasm.Scada.Mining.Hmi

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mimic
open FSharp.Wasm.Scada.ControlRoom

/// The panel at the side of an area's picture: the equipment of the area as a list, and, for the drive or the loop that is picked, its faceplate: what it is doing, and the buttons that an operator
/// has for it.  What the controller will not do (start a drive whose interlock is open) it says, and does not offer.
module Faceplate =

    let width : float32 = 300.0f

    let private statusText (s: DriveStatus) : string =
        match s with
        | DriveStatus.Off -> "Stopped"
        | DriveStatus.Starting -> "Starting"
        | DriveStatus.On -> "Running"
        | DriveStatus.Coasting -> "Coasting"
        | DriveStatus.Faulted -> "Tripped"

    let private statusTone (s: DriveStatus) : Shell.Tone =
        match s with
        | DriveStatus.Off -> Shell.Neutral
        | DriveStatus.Starting | DriveStatus.Coasting -> Shell.Warn
        | DriveStatus.On -> Shell.Good
        | DriveStatus.Faulted -> Shell.Alert

    /// The loops that control something in this area (the area of the instrument they measure).
    let loopsOf (area: string) : Loop list = Control.loops |> List.filter (fun l -> (Look.tag l.Pv).Area = area)

    /// The name of a loop's controller as a P&ID writes it: the instrument that it controls, with the C of a controller: `LIT-102` is `LIC-102`.
    let controllerTag (l: Loop) : string = l.Pv.Replace("IT-", "IC-")

    /// What an operator doses by hand in an area: the name of the set point, its title, its unit, its range and the command that sets it.
    let private dosesOf (area: string) : (string * string * string * float * float * (float -> Command)) list =
        match area with
        | Areas.Milling -> [ "mw_ratio", "Mill water ratio", "m³/t", 0.15, 0.6, MillWaterRatio ]
        | Areas.Flotation -> [ "collector", "Collector", "g/t", 0.0, 50.0, Collector; "air", "Air to the cells", "m³/min", 20.0, 80.0, AirFlow ]
        | Areas.Thickening -> [ "flocc", "Flocculant", "g/t", 0.0, 40.0, Flocculant ]
        | _ -> []

    /// A slider with its name and its value over it, for one of the doses.
    let private dose (ui: Ui<Msg>) (m: Model) (w: float32) (name: string, title: string, unit: string, lo: float, hi: float, command: float -> Command) : float32 * Scene =
        let v = m.Plant.Dose name
        let shown = if hi <= 1.0 then sprintf "%.2f" v else sprintf "%.0f" v
        50.0f, Look.column 4.0f
                 [ 14.0f, Look.pair ui w title (shown + " " + unit) Tone.Normal
                   32.0f, Slider.viewNamed ui ("plate/dose/" + name) title { Min = float32 lo; Max = float32 hi; Value = float32 v; Width = w; OnChange = (fun x -> ui.Send(Cmd(command (float x)))) } ]

    /// What a panel is made of: its height and its scene.
    let private panel (gap: float32) (items: (float32 * Scene) list) : float32 * Scene = Look.columnHeight gap items, Look.column gap items

    let private list (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) : float32 * Scene =
        let p = m.Plant
        let th = ui.Theme
        let drives =
            [ for i in Drives.ofArea area ->
                let d = Drives.all.[i]
                let id = "plate/drive/" + d.Id
                (Look.rowHeight ui, Look.listRow ui id w false (Mimic.stateColor th (Look.activity p i)) (d.Id + "  " + d.Name) (statusText (p.Status i)) (d.Name + ", " + statusText (p.Status i)) (fun () -> ui.Send(Select(Drive i)))) ]
        let loops =
            [ for l in loopsOf area ->
                let id = "plate/loop/" + l.Name
                let auto = p.LoopAuto l.Name
                (Look.rowHeight ui, Look.listRow ui id w false (if auto then th.Success else Mimic.amber) (controllerTag l + "  " + l.Title) (if auto then "Auto" else "Manual") (l.Title + ", " + (if auto then "automatic" else "manual")) (fun () -> ui.Send(Select(Loop l.Name)))) ]
        let heading (s: string) = (22.0f, Mimic.label ui (ui.Theme.FontSize - 3.0f) th.TextMuted 4.0f 4.0f s)
        let doses = dosesOf area |> List.map (dose ui m w)
        panel 2.0f ([ heading "Drives" ] @ drives @ [ heading "Control loops" ] @ loops @ (if doses.IsEmpty then [] else heading "Dosing" :: doses))

    let private drive (ui: Ui<Msg>) (m: Model) (i: int) (w: float32) : float32 * Scene =
        let p = m.Plant
        let th = ui.Theme
        let d = Drives.all.[i]
        let status = p.Status i
        let manual = p.Manual i
        let permitted = p.Permitted i
        let st = p.Field.Drives.[i]
        let send c = fun () -> ui.Send(Cmd c)
        let hint =
            if status = DriveStatus.Faulted then "The protection has tripped this drive: reset the trips once the cause is gone."
            elif not manual then "In automatic the group's sequence starts and stops this drive. Switch to manual to do it by hand."
            elif not permitted then "The interlock is open: the controller will not start it."
            else "Manual: the start and stop buttons act on this drive alone."
        panel 10.0f
            [ 34.0f, Look.button ui "plate/back" "‹  Equipment" Button.Ghost true (fun () -> ui.Send(Key "Escape"))
              24.0f, Group [ Look.pill ui { Text = statusText status; Tone = statusTone status }
                             shift (Ui.textWidth ui (th.FontSize - 2.0f) (statusText status) + 36.0f) 0.0f (Look.pill ui { Text = (if manual then "Manual" else "Automatic"); Tone = (if manual then Shell.Warn else Shell.Neutral) }) ]
              14.0f, Look.pair ui w "Rated power" (sprintf "%.0f kW" d.Kw) Tone.Normal
              14.0f, Look.pair ui w (if d.Variable then "Speed (reference " + sprintf "%.0f" (100.0 * st.Ref) + " %)" else "Speed") (sprintf "%.0f %%" (100.0 * st.Speed)) Tone.Normal
              8.0f, Look.bar ui w (float32 st.Speed) (Mimic.stateColor th (Look.activity p i))
              14.0f, Look.pair ui w "Interlock" (if permitted then "Permitted" else "Blocked") (if permitted then Tone.Normal else Tone.Warning)
              Look.rowHeight ui, Toggle.view ui ("plate/manual/" + d.Id) "Manual mode" manual (fun on -> ui.Send(Cmd(DriveManual(i, on))))
              34.0f, Group [ Look.button ui "plate/start" "Start" Button.Primary (manual && permitted && status = DriveStatus.Off) (send (StartDrive i))
                             shift 92.0f 0.0f (Look.button ui "plate/stop" "Stop" Button.Secondary (manual && (status = DriveStatus.On || status = DriveStatus.Starting)) (send (StopDrive i))) ]
              (if status = DriveStatus.Faulted then 34.0f, Look.button ui "plate/reset" "Reset trips" Button.Danger true (send ResetTrips) else 0.0f, Empty)
              60.0f, Mimic.wrapped ui (th.FontSize - 3.0f) th.TextMuted w hint ]

    let private loop (ui: Ui<Msg>) (m: Model) (name: string) (w: float32) : float32 * Scene =
        let p = m.Plant
        let th = ui.Theme
        let l = Control.loop name
        let t = Look.tag l.Pv
        let auto = p.LoopAuto name
        let sp = p.LoopSetPoint name
        let out = p.LoopOutput name
        let (lo, hi) = t.Range
        let unit = if t.Unit = "" then "" else " " + t.Unit
        panel 10.0f
            [ 34.0f, Look.button ui "plate/back" "‹  Equipment" Button.Ghost true (fun () -> ui.Send(Key "Escape"))
              14.0f, Look.pair ui w "Process value" (Look.text p l.Pv) (Look.tone p l.Pv)
              14.0f, Look.pair ui w "Set point" (Look.number t.Decimals sp + unit) Tone.Normal
              36.0f, Slider.viewNamed ui ("plate/sp/" + name) ("Set point of " + l.Title) { Min = float32 lo; Max = float32 hi; Value = float32 sp; Width = w; OnChange = (fun v -> ui.Send(Cmd(LoopSetPoint(name, float v)))) }
              14.0f, Look.pair ui w "Output" (sprintf "%.0f %%" (100.0 * out)) Tone.Normal
              8.0f, Look.bar ui w (float32 out) th.Indicator
              Look.rowHeight ui, Toggle.view ui ("plate/auto/" + name) "Automatic" auto (fun on -> ui.Send(Cmd(LoopAuto(name, on))))
              (if auto then 0.0f, Empty
               else 36.0f, Slider.viewNamed ui ("plate/out/" + name) ("Output of " + l.Title) { Min = float32 l.Min; Max = float32 l.Max; Value = float32 out; Width = w; OnChange = (fun v -> ui.Send(Cmd(LoopOutput(name, float v)))) })
              60.0f, Mimic.wrapped ui (th.FontSize - 3.0f) th.TextMuted w (if auto then "The controller holds the set point by moving the output." else "Manual: the output is yours; the controller does not move it.") ]

    /// What the panel shows for an area: the title of its card, and the content with the height it needs for a width of `w`.  A selection that belongs to another area is not shown here.
    let private content (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) : string * float32 * (float32 * Scene) =
        let mine (s: Selection) =
            match s with
            | Drive i -> Drives.all.[i].Area = area
            | Loop n -> (Look.tag (Control.loop n).Pv).Area = area
        match m.Selected with
        | Some(Drive i as s) when mine s -> Drives.all.[i].Id + "  " + Drives.all.[i].Name, 4.0f, drive ui m i w
        | Some(Loop n as s) when mine s -> controllerTag (Control.loop n) + "  " + (Control.loop n).Title, 4.0f, loop ui m n w
        | _ -> "Equipment", 0.0f, list ui m area w

    /// The panel for an area: `h` high.
    let view (ui: Ui<Msg>) (m: Model) (area: string) (h: float32) : Scene =
        let (title, top, (_, body)) = content ui m area (width - 28.0f)
        Look.card ui width h title (shift 14.0f top body)

    /// The panel of a phone, `w` wide, as high as its content: the height and the scene.
    let phoneView (ui: Ui<Msg>) (m: Model) (area: string) (w: float32) : float32 * Scene =
        let (title, top, (h, body)) = content ui m area (w - 28.0f)
        let cardH = 34.0f + top + h + 14.0f
        cardH, Look.card ui w cardH title (shift 14.0f top body)
