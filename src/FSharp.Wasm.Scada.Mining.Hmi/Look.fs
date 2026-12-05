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

/// What every page of the control room needs: a number as the operator reads it, what a reading and an alarm look like, the pill of a state, and the few shapes (a card, a pair of label and value, a
/// button) that the pages are made of.  What a page draws is the page's; how a value is written and what colour a state is, is written once here.
module Look =

    // ---- numbers and words -------------------------------------------------------------------------------------------------------------------------------------------

    let private valid (v: float) : bool = not (Double.IsNaN v || Double.IsInfinity v)

    /// A value with the decimals of its tag; a dash for what is not a number (a bad reading).
    let number (decimals: int) (v: float) : string =
        if not (valid v) then "—"
        else
            match decimals with
            | 0 -> sprintf "%.0f" v
            | 1 -> sprintf "%.1f" v
            | 2 -> sprintf "%.2f" v
            | _ -> sprintf "%.3f" v

    /// The time of the plant as a clock: hours, minutes, seconds.
    let clock (seconds: float) : string =
        let s = int (max 0.0 seconds)
        sprintf "%02d:%02d:%02d" (s / 3600) (s / 60 % 60) (s % 60)

    // ---- the instruments ---------------------------------------------------------------------------------------------------------------------------------------------

    let private levelTone (l: Level) : Tone =
        match l with
        | Level.Normal -> Tone.Normal
        | Level.Low | Level.High -> Tone.Warning
        | Level.LowLow | Level.HighHigh -> Tone.Alarm
        | Level.Fault -> Tone.Fault

    /// The tag of an instrument and where it is in the plant's tables.
    let tag (id: string) : Tag = Points.all.[Points.index id].Tag

    /// The value of an instrument, read off the field.
    let value (p: Plant) (id: string) : float = Points.read id p.Field

    /// The value with its unit: `7 612 kW` is written `7612 kW`.
    let text (p: Plant) (id: string) : string =
        let t = tag id
        let v = number t.Decimals (value p id)
        if t.Unit = "" then v else v + " " + t.Unit

    /// How the alarm of an instrument looks: its tone follows its level, whether anyone has acknowledged it or not.
    let tone (p: Plant) (id: string) : Tone = levelTone p.Alarms.States.[Points.index id].Level

    let reading (p: Plant) (id: string) : Mimic.Reading = { Tag = id; Value = text p id; Tone = tone p id }

    /// A value between 0 and 1 across the range of the instrument.
    let fraction (p: Plant) (id: string) : float32 =
        let (lo, hi) = (tag id).Range
        if hi <= lo then 0.0f else float32 (max 0.0 (min 1.0 ((value p id - lo) / (hi - lo))))

    // ---- drives and groups ---------------------------------------------------------------------------------------------------------------------------------------------

    let activity (p: Plant) (i: int) : Activity =
        match p.Status i with
        | DriveStatus.Off -> Activity.Idle
        | DriveStatus.Starting -> Activity.Starting
        | DriveStatus.On -> Activity.Running
        | DriveStatus.Coasting -> Activity.Stopping
        | DriveStatus.Faulted -> Activity.Tripped

    let groupActivity (g: GroupState) : Activity =
        match g with
        | GroupState.Stopped | GroupState.Waiting -> Activity.Idle
        | GroupState.Starting -> Activity.Starting
        | GroupState.Running -> Activity.Running
        | GroupState.Stopping -> Activity.Stopping
        | GroupState.Tripped -> Activity.Tripped

    let groupChip (g: GroupState) : Shell.Chip =
        match g with
        | GroupState.Stopped -> { Text = "Stopped"; Tone = Shell.Neutral }
        | GroupState.Waiting -> { Text = "Waiting"; Tone = Shell.Warn }
        | GroupState.Starting -> { Text = "Starting"; Tone = Shell.Warn }
        | GroupState.Running -> { Text = "Running"; Tone = Shell.Good }
        | GroupState.Stopping -> { Text = "Stopping"; Tone = Shell.Warn }
        | GroupState.Tripped -> { Text = "Tripped"; Tone = Shell.Alert }

    let areaGroup (p: Plant) (area: string) : GroupState = p.Group (Control.groupOfArea area).Name

    /// What the plant as a whole is doing, in one pill.
    let plantChip (p: Plant) : Shell.Chip =
        let states = Control.groups |> List.map (fun g -> p.Group g.Name)
        let any s = List.contains s states
        if p.EmergencyStopped then { Text = "Emergency stop"; Tone = Shell.Alert }
        elif any GroupState.Tripped then { Text = "Plant tripped"; Tone = Shell.Alert }
        elif List.forall (fun s -> s = GroupState.Running) states then { Text = "Plant running"; Tone = Shell.Good }
        elif List.forall (fun s -> s = GroupState.Stopped) states then { Text = "Plant stopped"; Tone = Shell.Neutral }
        elif any GroupState.Stopping && not (any GroupState.Starting) then { Text = "Plant stopping"; Tone = Shell.Warn }
        else { Text = "Plant starting"; Tone = Shell.Warn }

    // ---- alarms ------------------------------------------------------------------------------------------------------------------------------------------------------------

    let priorityTone (pr: Priority) : Shell.Tone =
        match pr with
        | Priority.Critical | Priority.High -> Shell.Alert
        | Priority.Medium -> Shell.Warn
        | Priority.Low -> Shell.Info

    let priorityName (pr: Priority) : string =
        match pr with
        | Priority.Critical -> "Critical"
        | Priority.High -> "High"
        | Priority.Medium -> "Medium"
        | Priority.Low -> "Low"

    /// What the alarm of a tag says, in the words of the screen: the protection of a drive has tripped, an instrument is high.
    let levelName (t: Tag) (l: Level) : string =
        if t.Id.EndsWith ".TRIP" then "Tripped"
        else
            match l with
            | Level.Normal -> "Normal"
            | Level.Low -> "Low"
            | Level.LowLow -> "Low low"
            | Level.High -> "High"
            | Level.HighHigh -> "High high"
            | Level.Fault -> "Bad signal"

    /// What the alarm of a tag says now, and that it has returned to normal while nobody has looked at it.
    let stateName (t: Tag) (s: State) : string = levelName t s.Level + (if s.Lifecycle = ReturnedUnacknowledged then " (returned)" else "")

    /// The alarms that wait for a person: those that are still on first (they say what is wrong now), the most important and the newest first; what has returned to normal after them.
    let waiting (a: Alarms) : int list =
        Alarms.summary a
        |> List.filter (fun i -> Alarm.needsAttention a.States.[i])
        |> List.partition (fun i -> a.States.[i].Level <> Level.Normal)
        |> fun (on, back) -> on @ back

    /// The pill of a count of alarms in the colour of the worst of them.
    let countBadge (c: Counts) : Shell.Badge option =
        if c.Unacknowledged = 0 then None
        else Some { Count = c.Unacknowledged; Tone = (match c.Worst with Some pr -> priorityTone pr | None -> Shell.Info) }

    // ---- shapes of a page ---------------------------------------------------------------------------------------------------------------------------------------------

    let pill (ui: Ui<'m>) (c: Shell.Chip) : Scene = fst (Shell.pill ui c)

    let private small (ui: Ui<'m>) : float32 = ui.Theme.FontSize - 2.0f

    /// A card of `w` by `h` with its title at the top left; what is in it starts under the title.
    let card (ui: Ui<'m>) (w: float32) (h: float32) (title: string) (content: Scene) : Scene =
        let th = ui.Theme
        Group [ rectangle { bounds 0.0f 0.0f w h; radius 10.0f; fill th.Surface; stroke th.Border 1.0f }
                Mimic.label ui (small ui) th.TextMuted 14.0f 11.0f title
                shift 0.0f 34.0f content ]

    /// A name at the left and its value at the right edge of `w`, the value in the colour of its tone.
    let pair (ui: Ui<'m>) (w: float32) (name: string) (v: string) (t: Tone) : Scene =
        let th = ui.Theme
        let px = small ui
        Group [ Mimic.label ui px th.TextMuted 0.0f 0.0f name
                Mimic.label ui px (Mimic.ink th t) (w - Ui.textWidth ui px v) 0.0f v ]

    /// A bar of `w` filled to `v` (0 to 1) in `color`.
    let bar (ui: Ui<'m>) (w: float32) (v: float32) (color: Color) : Scene =
        let th = ui.Theme
        let f = max 0.0f (min 1.0f v)
        Group [ rectangle { bounds 0.0f 0.0f w 6.0f; radius 3.0f; fill th.SurfaceRaised }
                (if f > 0.01f then rectangle { bounds 0.0f 0.0f (max 6.0f (w * f)) 6.0f; radius 3.0f; fill color } else Empty) ]

    let button (ui: Ui<'m>) (id: string) (title: string) (variant: Button.Variant) (enabled: bool) (onClick: unit -> unit) : Scene =
        Button.view ui id { Button.make title onClick with Variant = variant; Disabled = not enabled }

    /// `scene`, drawn for a design of `design` pixels, scaled to fit the room `room` and centred in it: the picture of an area is drawn once and fits the window it is shown in.
    let fit (room: Vec2) (design: Vec2) (scene: Scene) : Scene =
        let s = max 0.1f (min (room.X / design.X) (room.Y / design.Y))
        shift ((room.X - design.X * s) * 0.5f) ((room.Y - design.Y * s) * 0.5f) (Scene.scale s s scene)

    /// What is in `items` (each with its height) one under the other, `gap` apart, from the origin down.
    let column (gap: float32) (items: (float32 * Scene) list) : Scene =
        items
        |> List.fold (fun (y, acc) (h, s) -> (y + h + gap, shift 0.0f y s :: acc)) (0.0f, [])
        |> snd
        |> List.rev
        |> Group

    /// `s` shortened with an ellipsis so that it is at most `maxW` pixels wide at `px`.
    let truncate (ui: Ui<'m>) (px: float32) (maxW: float32) (s: string) : string =
        let rec cut (n: int) : string = if n <= 1 || Ui.textWidth ui px (s.Substring(0, n) + "…") <= maxW then s.Substring(0, n) + "…" else cut (n - 1)
        if Ui.textWidth ui px s <= maxW then s else cut (s.Length - 1)

    /// A row of a list: a dot in the colour of a state, a title, a word at the right, the whole row a button.  `selected` is the row whose faceplate is open.
    let listRow (ui: Ui<'m>) (id: string) (w: float32) (selected: bool) (dot: Color) (title: string) (right: string) (name: string) (onClick: unit -> unit) : Scene =
        let th = ui.Theme
        let h = 30.0f
        let px = small ui
        let top = (h - px * 1.2f) * 0.5f
        let face =
            Group [ rectangle { bounds 0.0f 0.0f w h; radius 6.0f; fill (if selected then th.SurfaceRaised elif Ui.isHover ui id then Color.withAlpha 0.6f th.SurfaceRaised else Color.Transparent) }
                    rectangle { bounds 8.0f ((h - 10.0f) * 0.5f) 10.0f 10.0f; radius 5.0f; fill dot }
                    Mimic.label ui px th.Text 26.0f top (truncate ui px (w - 26.0f - 16.0f - Ui.textWidth ui px right) title)
                    Mimic.label ui px th.TextMuted (w - 10.0f - Ui.textWidth ui px right) top right
                    Ui.focusRing ui id w h 6.0f ]
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> onClick () | _ -> ()
        Ui.semantic ui id Role.Button name (fun s -> { s with Selected = selected }) act (Ui.interactive ui id onClick face)

    /// A count in a small pill on a corner of what it counts: the alarms of an area that wait for a person.
    let badge (ui: Ui<'m>) (b: Shell.Badge) : Scene =
        let th = ui.Theme
        let px = small ui - 1.0f
        let s = Shell.badgeText b.Count
        let w = max 20.0f (Ui.textWidth ui px s + 12.0f)
        // dark text on the amber and the green, white on the red and the blue: whichever is at least 4.5 : 1
        let ink = if b.Tone = Shell.Warn || b.Tone = Shell.Good then hex 0x0B1220 else hex 0xFFFFFF
        Group [ rectangle { bounds 0.0f 0.0f w 18.0f; radius 9.0f; fill (Shell.toneAccent th b.Tone) }
                Mimic.label ui px ink ((w - Ui.textWidth ui px s) * 0.5f) ((18.0f - px * 1.2f) * 0.5f) s ]

    /// The width of a button with this text (what `Button.view` makes of it).
    let buttonWidth (ui: Ui<'m>) (title: string) : float32 = Ui.textWidth ui ui.Theme.FontSize title + ui.Theme.PadX * 2.0f
