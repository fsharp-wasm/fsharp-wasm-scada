namespace FSharp.Wasm.Scada.ControlRoom

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mimic

/// What the alarm board reads of a plant and what it asks of the program that holds it.  The points are numbered as the plant numbers them: the alarms of `Alarms` are the alarms of `Tags`, in
/// the same order.
type BoardContext =
    { Tags: Tag[]
      /// The areas of the plant, in the order of its menu: the board filters by them.
      Areas: string list
      Alarms: Alarms
      /// The area the board lists; "" for all of them.
      Filter: string
      /// The reading of a point as the plant has it now.
      Read: int -> float
      /// Where the alarm of a point leads: the page of its area, and for the protection of a drive the drive's faceplate.
      Show: int -> unit
      Acknowledge: int -> unit
      AcknowledgeAll: unit -> unit
      Shelve: int -> unit
      Unshelve: int -> unit
      SetFilter: string -> unit }

/// The alarm summary of ISA-18.2: what is active or waits for a person, the most important and the newest first, and what happened (the journal).  An alarm is acknowledged by a person, shelved while it
/// is being worked on, and comes back when it is unshelved.  The same row is the list of the overview.
module AlarmBoard =

    let private rowHeight : float32 = 38.0f

    /// The tag with this id: the journal names its entries by id.
    let private tagOf (c: BoardContext) (id: string) : Tag = c.Tags |> Array.find (fun t -> t.Id = id)

    /// One alarm as a row of `w` pixels.  A row that waits for a person has a dot that beats; with `ack` it has the buttons that an operator has for it.
    let row (ui: Ui<'m>) (c: BoardContext) (i: int) (w: float32) (ack: bool) : Scene =
        let th = ui.Theme
        let t = c.Tags.[i]
        let s = c.Alarms.States.[i]
        let px = th.FontSize - 2.0f
        let top = (rowHeight - px * 1.2f) * 0.5f
        let waiting = Alarm.needsAttention s
        let accent = Shell.toneAccent th (Look.priorityTone t.Priority)
        let beat = if waiting then 0.55f + 0.45f * MathF.Sin(ui.Time * 0.008f) else 1.0f
        let trip = t.Id.EndsWith ".TRIP"
        let valueText = if trip then "" else Look.number t.Decimals (c.Read i) + (if t.Unit = "" then "" else " " + t.Unit)
        // what is right of the description: the value (70), the level (110) and, for the list that acknowledges, the two buttons (150)
        let reserved = if ack then 340.0f else 190.0f
        let descW = max 60.0f (w - 200.0f - reserved)
        let level = Look.stateName t s
        let levelTone = match s.Level with Level.LowLow | Level.HighHigh -> Tone.Alarm | Level.Normal -> Tone.Normal | Level.Fault -> Tone.Fault | _ -> Tone.Warning
        let id = "alarm/" + t.Id
        let face =
            Group [ rectangle { bounds 0.0f 0.0f w rowHeight; radius 6.0f; fill (if Ui.isHover ui id then Color.withAlpha 0.7f th.SurfaceRaised else Color.Transparent) }
                    rectangle { bounds 0.0f 4.0f 4.0f (rowHeight - 8.0f); radius 2.0f; fill accent }
                    (if waiting then Opacity(beat, Mimic.disc 20.0f (rowHeight * 0.5f) 5.0f accent) else Mimic.ring 20.0f (rowHeight * 0.5f) 5.0f Color.Transparent th.TextMuted 1.5f)
                    Mimic.label ui px th.TextMuted 34.0f top (Look.clock s.Since)
                    Mimic.label ui px th.Text 100.0f top t.Id
                    Mimic.label ui px th.TextMuted 200.0f top (Look.truncate ui px descW t.Description)
                    Mimic.label ui px th.Text (w - reserved + 10.0f) top valueText
                    Mimic.label ui px (Mimic.ink th levelTone) (w - reserved + 84.0f) top (Look.truncate ui px 106.0f level)
                    Ui.focusRing ui id w rowHeight 6.0f ]
        let name = t.Id + " " + t.Description + ", " + level + (if waiting then ", waiting for acknowledgement" else "")
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> c.Show i | _ -> ()
        let body = Ui.semantic ui id Role.Button name (fun s -> s) act (Ui.interactive ui id (fun () -> c.Show i) face)
        if not ack then body
        else
            Group [ body
                    shift (w - 150.0f) ((rowHeight - 34.0f) * 0.5f) (Look.button ui ("alarm/ack/" + t.Id) "Ack" Button.Secondary waiting (fun () -> c.Acknowledge i))
                    shift (w - 92.0f) ((rowHeight - 34.0f) * 0.5f) (Look.button ui ("alarm/shelve/" + t.Id) "Shelve" Button.Ghost true (fun () -> c.Shelve i)) ]

    let private headerButton (ui: Ui<'m>) (w: float32) (id: string) (title: string) (enabled: bool) (act: unit -> unit) : Scene =
        shift (w - 14.0f - Look.buttonWidth ui title) 2.0f (Look.button ui id title Button.Secondary enabled act)

    /// The card of the overview: the alarms that matter now, as many rows as the room has.
    /// The card of the active alarms; `idle` draws what is in it while nothing is active (given the room that is left under the title).
    let summary (ui: Ui<'m>) (c: BoardContext) (w: float32) (h: float32) (idle: float32 -> float32 -> Scene) : Scene =
        let th = ui.Theme
        let a = c.Alarms
        let n = Alarms.countAll a
        let all = Alarms.summary a
        let rows = max 1 (int ((h - 34.0f - 16.0f) / rowHeight))
        let more = all.Length - rows
        let body =
            if all.IsEmpty then idle w (h - 34.0f)
            else
                Group [ Group [ for k in 0 .. (min rows all.Length) - 1 -> shift 8.0f (4.0f + float32 k * rowHeight) (row ui c all.[k] (w - 16.0f) false) ]
                        (if more > 0 then Mimic.label ui (th.FontSize - 3.0f) th.TextMuted 14.0f (4.0f + float32 rows * rowHeight - 2.0f) (sprintf "and %d more on the alarm page" more) else Empty) ]
        Group [ Look.card ui w h (sprintf "Alarms  ·  %d active, %d waiting for a person" n.Active n.Unacknowledged) body
                headerButton ui w "alarm/ack-all" "Acknowledge all" (n.Unacknowledged > 0) (fun () -> c.AcknowledgeAll ()) ]

    let private kindName (k: EventKind) : string =
        match k with
        | EventKind.Raised -> "raised"
        | EventKind.Escalated -> "escalated"
        | EventKind.Eased -> "eased"
        | EventKind.Returned -> "returned"
        | EventKind.Cleared -> "cleared"
        | EventKind.Acknowledged -> "acknowledged"

    let private journal (ui: Ui<'m>) (c: BoardContext) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let px = th.FontSize - 2.0f
        let rows = max 1 (int ((h - 34.0f - 12.0f) / 24.0f))
        let entries =
            c.Alarms.Journal
            |> List.filter (fun e -> c.Filter = "" || (tagOf c e.Tag).Area = c.Filter)
            |> List.truncate rows
        // The columns follow the text: a tag such as `CR-101.TRIP` is wider than a loop's `JIT-101`.
        let timeW = Ui.textWidth ui px "00:00:00" + 14.0f
        let tagW = entries |> List.fold (fun acc e -> max acc (Ui.textWidth ui px e.Tag)) 0.0f |> (+) 14.0f
        let line (k: int) (e: Entry) =
            let t = tagOf c e.Tag
            let tone = match e.Kind with EventKind.Acknowledged | EventKind.Cleared -> Tone.Normal | _ -> (match e.Level with Level.LowLow | Level.HighHigh -> Tone.Alarm | _ -> Tone.Warning)
            shift 14.0f (6.0f + float32 k * 24.0f)
                (Group [ Mimic.label ui px th.TextMuted 0.0f 0.0f (Look.clock e.Time)
                         Mimic.label ui px th.Text timeW 0.0f e.Tag
                         Mimic.label ui px (Mimic.ink th tone) (timeW + tagW) 0.0f (kindName e.Kind + (if e.Kind = EventKind.Acknowledged || e.Kind = EventKind.Cleared then "" else "  " + Look.levelName t e.Level)) ])
        Look.card ui w h "Journal" (if entries.IsEmpty then Mimic.label ui px th.TextMuted 14.0f 10.0f "Nothing has happened yet." else Group (entries |> List.mapi line))

    /// The page: the alarms of an area (or of all), what is shelved, and the journal beside them.
    let view (ui: Ui<'m>) (c: BoardContext) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let pad = 16.0f
        let journalW = min 360.0f (w * 0.3f)
        let listW = w - 3.0f * pad - journalW
        let a = c.Alarms
        let pick (i: int) = c.Filter = "" || c.Tags.[i].Area = c.Filter
        let active = Alarms.summary a |> List.filter pick
        let shelved = Alarms.shelved a |> List.filter pick
        let n = Alarms.count (fun t -> c.Filter = "" || t.Area = c.Filter) a
        let tabs =
            Tabs.view ui "alarm/filter"
                (Tabs.make ({ Id = ""; Title = "All"; Closable = false } :: [ for area in c.Areas -> { Id = area; Title = area; Closable = false } ]) c.Filter (fun id -> c.SetFilter id))
        let top = Tabs.height ui + 14.0f
        let cardH = h - top - 2.0f * pad
        let rows = max 1 (int ((cardH - 34.0f - 16.0f - float32 (min shelved.Length 4) * rowHeight - (if shelved.IsEmpty then 0.0f else 34.0f)) / rowHeight))
        let list =
            if active.IsEmpty then Mimic.label ui (th.FontSize - 1.0f) th.TextMuted 14.0f 10.0f "No active alarms."
            else Group [ for k in 0 .. (min rows active.Length) - 1 -> shift 8.0f (4.0f + float32 k * rowHeight) (row ui c active.[k] (listW - 16.0f) true) ]
        let shelvedY = 4.0f + float32 (min rows (max 1 active.Length)) * rowHeight + 12.0f
        let shelvedPart =
            if shelved.IsEmpty then Empty
            else
                shift 8.0f shelvedY
                    (Look.column 2.0f
                        ((22.0f, Mimic.label ui (th.FontSize - 3.0f) th.TextMuted 6.0f 4.0f (sprintf "Shelved (%d): they tell nobody until they are put back" shelved.Length))
                         :: [ for i in List.truncate 4 shelved ->
                                (rowHeight,
                                 Group [ Mimic.label ui (th.FontSize - 2.0f) th.TextMuted 14.0f 7.0f (c.Tags.[i].Id + "  " + c.Tags.[i].Description)
                                         shift (listW - 16.0f - 100.0f) -2.0f (Look.button ui ("alarm/unshelve/" + c.Tags.[i].Id) "Unshelve" Button.Ghost true (fun () -> c.Unshelve i)) ]) ]))
        Group [ shift pad pad tabs
                shift (pad + listW - Look.buttonWidth ui "Acknowledge all") pad (Look.button ui "alarm/ack-all" "Acknowledge all" Button.Secondary (n.Unacknowledged > 0) (fun () -> c.AcknowledgeAll ()))
                shift pad (pad + top) (Look.card ui listW cardH (sprintf "%d active, %d waiting for a person" n.Active n.Unacknowledged) (Group [ list; shelvedPart ]))
                shift (2.0f * pad + listW) (pad + top) (journal ui c journalW cardH) ]
