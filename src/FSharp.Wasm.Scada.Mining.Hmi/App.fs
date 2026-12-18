namespace FSharp.Wasm.Scada.Mining.Hmi

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Icons
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mimic
open FSharp.Wasm.Scada.ControlRoom

/// The control room as one window: the shell of the gui library (its header, the menu of the areas with the alarms that wait in each, the alarm banner and the status bar) around the page that the menu has
/// open.  `view` is a pure function of the model and the clock; `App` is the object that a host holds: it advances the plant by the time that has passed and builds the scene.
module Mining =

    let private icon (th: Theme) (g: FSharp.Wasm.Icons.Icon) : Scene = IconScene.view 22.0f th.TextMuted g

    let private glyph (page: string) : FSharp.Wasm.Icons.Icon =
        match page with
        | Pages.Overview -> Glyphs.overview
        | Areas.Crushing -> Glyphs.crushing
        | Areas.Milling -> Glyphs.milling
        | Areas.Flotation -> Glyphs.flotation
        | Areas.Thickening -> Glyphs.thickening
        | Areas.Utilities -> Glyphs.utilities
        | Pages.Alarms -> Glyphs.alarms
        | Pages.Trends -> Glyphs.trends
        | _ -> Glyphs.simulator

    let private title (page: string) : string =
        match page with
        | Pages.Overview -> "Overview"
        | Pages.Alarms -> "Alarms"
        | Pages.Trends -> "Trends"
        | Pages.Simulator -> "Simulator"
        | area -> area

    let private items (ui: Ui<Msg>) (m: Model) : Shell.NavItem list =
        let a = m.Plant.Alarms
        Pages.all
        |> List.mapi (fun k page ->
            let badge =
                match page with
                | Pages.Overview | Pages.Alarms -> Look.countBadge (Alarms.countAll a)
                | area when Pages.isArea area -> Look.countBadge (Alarms.countArea area a)
                | _ -> None
            { Id = page; Title = title page; Icon = icon ui.Theme (glyph page); Hint = string (k + 1); Badge = badge })

    /// The strip under the header: the alarm that waits longest for a person, or the word that there is none.
    let private banner (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let a = m.Plant.Alarms
        let px = th.FontSize - 1.0f
        let top = (h - px * 1.2f) * 0.5f
        match Look.waiting a with
        | [] ->
            Group [ rectangle { bounds 0.0f 0.0f w h; fill (Color.withAlpha 0.10f th.Success) }
                    rectangle { bounds 0.0f (h - 1.0f) w 1.0f; fill th.Border }
                    Mimic.disc 24.0f (h * 0.5f) 4.0f th.Success
                    Mimic.label ui px th.TextMuted 40.0f top "No alarm is waiting for a person." ]
        | first :: rest ->
            let t = Points.tags.[first]
            let s = a.States.[first]
            let tone = Look.priorityTone t.Priority
            let accent = Shell.toneAccent th tone
            let beat = 0.55f + 0.45f * MathF.Sin(ui.Time * 0.008f)
            let more = if rest.IsEmpty then "" else sprintf "  and %d more" rest.Length
            let said = t.Id + "  " + t.Description + "  " + Look.stateName t s + more
            let (_, ink) = Shell.toneColors th tone
            let bg = fst (Shell.toneColors th tone)
            // on a phone the strip has no room for the long word, nor for the whole text
            let compact = Page.isNarrow w
            let ackTitle = if compact then "Ack" else "Acknowledge"
            let ackW = Look.buttonWidth ui ackTitle
            let said = if compact then Look.truncate ui px (w - 40.0f - ackW - 28.0f) said else said
            let act (x: SemanticAction) = match x with SemanticAction.Activate -> ui.Send(Go Pages.Alarms) | _ -> ()
            // a finger needs more than the line of text: on a phone the strip up to the button opens the alarm page
            let strip (label: Scene) =
                if not compact then label
                else Ui.interactive ui "banner" (fun () -> ui.Send(Go Pages.Alarms)) (Group [ rectangle { bounds 0.0f 0.0f (w - ackW - 28.0f) h; fill Color.Transparent }; label ])
            Group [ rectangle { bounds 0.0f 0.0f w h; fill bg }
                    rectangle { bounds 0.0f 0.0f 5.0f h; fill accent }
                    Opacity(beat, Mimic.disc 24.0f (h * 0.5f) 5.0f accent)
                    Ui.semantic ui "banner" Role.Region ("Alarm: " + said) (fun s -> s) act (said |> Mimic.label ui px ink 40.0f top |> strip)
                    shift (w - ackW - 16.0f) ((h - 34.0f) * 0.5f) (Look.button ui "banner/ack" ackTitle Button.Secondary true (fun () -> ui.Send(Cmd(Acknowledge first)))) ]

    let private page (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        match m.Page with
        | Pages.Overview -> Overview.view ui m w h
        | Pages.Alarms -> AlarmPage.view ui m w h
        | Pages.Trends -> TrendPage.view ui m m.Page w h
        | Pages.Simulator -> SimPage.view ui m m.Page w h
        | area -> Diagrams.view ui m area w h

    let private brand (ui: Ui<Msg>) : Scene =
        Group [ rectangle { bounds 0.0f 0.0f 28.0f 28.0f; radius 7.0f; fill ui.Theme.Accent }
                IconScene.view 18.0f ui.Theme.OnAccent Glyphs.crushing |> shift 5.0f 5.0f ]

    let view (ui: Ui<Msg>) (m: Model) (window: Vec2) : Scene =
        let p = m.Plant
        let frame =
            { Shell.make "Concentrator" (items ui m) m.Page (fun id -> ui.Send(Go id)) with
                Subtitle = "Copper concentrator, simulated"
                Brand = brand ui
                Header = [ Look.plantChip p; { Text = sprintf "plant time %s" (Look.clock p.Time); Tone = Shell.Neutral }; { Text = sprintf "simulation x%.0f" p.Speed; Tone = Shell.Info } ]
                Collapsed = m.Collapsed || window.X < 900.0f
                Banner = Empty
                BannerHeight = (if Page.isNarrow window.X then 44.0f else 40.0f)
                DrawerOpen = m.Drawer
                OnDrawer = (fun o -> ui.Send(Drawer o))
                Left = [ { Text = title m.Page; Tone = Shell.Neutral } ]
                Right = [ { Text = sprintf "%d drives asked, %.0f %% run" (p.Field.Drives |> Array.filter (fun d -> d.Cmd) |> Array.length) (100.0 * p.Kpi.Availability); Tone = Shell.Neutral } ] }
        let area = Shell.content frame window
        let withBanner = { frame with Banner = banner ui m window.X frame.BannerHeight }
        Ui.root ui (fun k -> if not (Shell.key withBanner k) then ui.Send(Key k)) (Shell.view ui "mining" withBanner window (page ui m area.W area.H))

/// What a host holds: the model, the clock, and the object that turns messages into the next model.  A message is handled at once, so that what a click does is on the screen in the next frame.
type App(text: ITextEngine, plant: Plant) =
    let mutable model = Model.init plant
    let mutable version = 0
    let mutable last = -1.0f

    member _.Model = model

    /// Counts the messages `update` has seen: a host that draws only what changed compares it between frames.
    member _.Version = version

    member _.Dispatch(msg: Msg) : unit =
        model <- Model.update model msg
        version <- version + 1

    /// The scene for a window of `size` at `time` (milliseconds since the host started): the plant has advanced by what the clock gave since the last scene.
    member this.Build(time: float32, size: Vec2) : Scene =
        if last >= 0.0f && time > last then model.Plant.Advance(float (time - last) * 0.001)
        last <- time
        let theme = if Page.isNarrow size.X then Theme.touch Theme.dark else Theme.dark
        let ui : Ui<Msg> = { Theme = theme; Text = text; State = model.Ui; Time = time; Lift = Gui; Send = this.Dispatch }
        Mining.view ui model size
