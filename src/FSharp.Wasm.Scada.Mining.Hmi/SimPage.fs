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

/// The simulator panel: how fast the plant's time runs, and the faults that the field can have.  An operator learns the plant by finding out from the screen what has gone wrong; this is where a trainer
/// (or a curious visitor) makes something go wrong.  The faults run for the time the field crew needs to put them right, and can be cleared at once.
module SimPage =

    let private speeds : (float * string) list = [ 1.0, "1×"; 5.0, "5×"; 20.0, "20×"; 60.0, "60×" ]

    /// How long a fault still has to run, as minutes and seconds.
    let private remaining (p: Plant) (f: Fault) (since: float) : string =
        let left = int (max 0.0 (Fault.duration f - (p.Time - since)))
        sprintf "%d:%02d left" (left / 60) (left % 60)

    let private activeSince (p: Plant) (f: Fault) : float option =
        p.Field.Faults |> List.tryPick (fun (k, since) -> if k = f then Some since else None)

    /// One fault: its name, what it does, whether it is on, and the button.
    let private faultRow (ui: Ui<Msg>) (m: Model) (w: float32) (f: Fault) : float32 * Scene =
        let th = ui.Theme
        let p = m.Plant
        let since = activeSince p f
        let on = since.IsSome
        let h = 78.0f
        let bw = Look.buttonWidth ui "Clear fault" + 4.0f
        let textW = w - bw - 40.0f
        let id = "sim/" + Fault.name f
        let status = match since with Some s -> Look.pill ui { Text = remaining p f s; Tone = Shell.Alert } | None -> Empty
        let button =
            match since with
            | Some _ -> Look.button ui (id + "/clear") "Clear fault" Button.Secondary true (fun () -> ui.Send(Cmd(Clear f)))
            | None -> Look.button ui (id + "/inject") "Inject fault" Button.Primary true (fun () -> ui.Send(Cmd(Inject f)))
        (h, Group [ rectangle { bounds 0.0f 0.0f w h; radius 8.0f; fill th.Surface; stroke (if on then th.Danger else th.Border) (if on then 2.0f else 1.0f) }
                    Mimic.label ui th.FontSize th.Text 14.0f 12.0f (Fault.name f)
                    shift (Ui.textWidth ui th.FontSize (Fault.name f) + 26.0f) 10.0f status
                    shift 14.0f 36.0f (Mimic.wrapped ui (th.FontSize - 3.0f) th.TextMuted textW (Fault.detail f))
                    shift (w - bw - 14.0f) ((h - 34.0f) * 0.5f) button ])

    let private faults (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let rows = Fault.all |> List.map (faultRow ui m (w - 28.0f))
        Look.card ui w h "Faults in the field" (shift 14.0f 4.0f (Look.column 10.0f rows))

    let private speedCard (ui: Ui<Msg>) (m: Model) (w: float32) : float32 * Scene =
        let th = ui.Theme
        let p = m.Plant
        let cw = w - 28.0f
        let gap = 8.0f
        let bw = (cw - gap * float32 (speeds.Length - 1)) / float32 speeds.Length
        let button (k: int) (v: float, title: string) =
            let current = abs (p.Speed - v) < 0.01
            shift (float32 k * (bw + gap)) 0.0f
                (Button.view ui ("sim/speed/" + title) { Button.make title (fun () -> ui.Send(Speed v)) with Variant = (if current then Button.Primary else Button.Secondary); Width = ValueSome bw })
        let h = 190.0f
        (h, Look.card ui w h "Simulation speed"
                (shift 14.0f 2.0f
                    (Look.column 12.0f
                        [ 34.0f, Group (List.mapi button speeds)
                          14.0f, Look.pair ui cw "Plant time" (Look.clock p.Time) Tone.Normal
                          14.0f, Look.pair ui cw "Running at" (sprintf "%.0f times real time" p.Speed) Tone.Normal
                          60.0f, Mimic.wrapped ui (th.FontSize - 3.0f) th.TextMuted cw "A minute of the clock is that many minutes of the plant. Faster shows the slow things (a thickener bed, the water tank); slower lets you follow a trip." ])))

    let private guide (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let cw = w - 28.0f
        let step (n: int) (text: string) = (46.0f, Group [ Mimic.label ui th.FontSize th.Indicator 0.0f 0.0f (string n); shift 22.0f 0.0f (Mimic.wrapped ui (th.FontSize - 2.0f) th.Text (cw - 22.0f) text) ])
        Look.card ui w h "What to do with it"
            (shift 14.0f 4.0f
                (Look.column 8.0f
                    [ step 1 "Inject a fault and watch the banner at the top: the alarm that comes first is rarely the cause."
                      step 2 "Open the area it points to, pick the drive or the loop, and read its faceplate."
                      step 3 "Trip the plant, reset the trips, start the areas in the order of the flow."
                      step 4 "Look at the trends to see what the loop did about it." ]))

    let view (ui: Ui<Msg>) (m: Model) (_page: string) (w: float32) (h: float32) : Scene =
        let pad = 16.0f
        let gutter = 12.0f
        let sideW = 360.0f
        let leftW = w - 2.0f * pad - gutter - sideW
        let bodyH = max 240.0f (h - 2.0f * pad)
        let (speedH, speed) = speedCard ui m sideW
        Group [ shift pad pad (faults ui m leftW bodyH)
                shift (w - pad - sideW) pad speed
                shift (w - pad - sideW) (pad + speedH + gutter) (guide ui m sideW (max 120.0f (bodyH - speedH - gutter))) ]
