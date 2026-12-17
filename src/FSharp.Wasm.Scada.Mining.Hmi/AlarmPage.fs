namespace FSharp.Wasm.Scada.Mining.Hmi

open FSharp.Gui
open FSharp.Graphics.Scene
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.ControlRoom

/// The alarm summary of the concentrator: the board of the control room (`ControlRoom.AlarmBoard`) given what the concentrator knows: its points, its areas, and the page and the faceplate an alarm
/// leads to (the protection of a drive opens the drive).
module AlarmPage =

    let private context (ui: Ui<Msg>) (m: Model) : BoardContext =
        { Tags = Points.tags
          Areas = Areas.all
          Alarms = m.Plant.Alarms
          Filter = m.Filter
          Read = fun i -> Points.all.[i].Read m.Plant.Field
          Show =
            fun i ->
                let t = Points.tags.[i]
                ui.Send(Go t.Area)
                if t.Id.EndsWith ".TRIP" then
                    match Drives.tryIndex (t.Id.Substring(0, t.Id.Length - 5)) with
                    | Some d -> ui.Send(Select(Drive d))
                    | None -> ()
          Acknowledge = fun i -> ui.Send(Cmd(Acknowledge i))
          AcknowledgeAll = fun () -> ui.Send(Cmd AcknowledgeAll)
          Shelve = fun i -> ui.Send(Cmd(Shelve i))
          Unshelve = fun i -> ui.Send(Cmd(Unshelve i))
          SetFilter = fun area -> ui.Send(Filter area) }

    /// One alarm as a row of `w` pixels; with `ack` it has the buttons that an operator has for it.
    let row (ui: Ui<Msg>) (m: Model) (i: int) (w: float32) (ack: bool) : Scene = AlarmBoard.row ui (context ui m) i w ack

    /// The card of the active alarms; `idle` draws what is in it while nothing is active.
    let summary (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) (idle: float32 -> float32 -> Scene) : Scene = AlarmBoard.summary ui (context ui m) w h idle

    /// The page: the alarms of an area (or of all), what is shelved, and the journal beside them.
    let view (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        Page.responsive ui "page" m.PageScroll (fun v -> ui.Send(PageScrolled v)) w h 320.0f (AlarmBoard.view ui (context ui m) w) (fun () -> AlarmBoard.phoneView ui (context ui m) w)

    /// The card of the active alarms for a phone, with the two-line rows.
    let phoneSummary (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) (idle: float32 -> float32 -> Scene) : Scene = AlarmBoard.phoneSummary ui (context ui m) w h idle
