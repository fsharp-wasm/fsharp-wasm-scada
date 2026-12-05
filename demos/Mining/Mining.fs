/// The module that becomes Demo.Mining.wasm: the exports are what runtime/gfx.js (`mount`) calls, plus the counts that a page's test reads (a canvas has no DOM to read).
///   start()                         bind the canvas
///   onResize(w, h, ratio)           CSS size of the canvas and the device pixel ratio
///   onPointer(kind, x, y, button)   kind 0 down, 1 up, 2 move, 3 leave
///   onWheel(dx, dy)
///   onKey(kind)                     kind 0 down, 1 up; the key name is fetched with Gfx.pendingKey
///   frame(nowMs)                    build, resolve, draw (the plant runs on the clock, so every frame is drawn: see CanvasHost.Frame)
module Demo.Mining

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mining.Hmi

/// The plant has run for half an hour of its own time when the page opens, so that the screen shows a concentrator at work: values that have history, drives that run, a trend that has a past.
[<Literal>]
let private WarmUp = 1800.0

/// All mutable state of the page, in one object (a module-level `let mutable` is a wasm global; this keeps it together).
type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let host = CanvasHost text
    let app = App(text, Plant.running WarmUp)

    member _.App = app
    member _.Resize(w: float32, h: float32, r: float32) = host.Resize(w, h, r)
    member _.Input(evt: InputEvent) = host.Input evt
    member _.Frame(nowMs: float) = host.Frame(nowMs, true, 0.0f, fun time size -> app.Build(time, size))

let private page = Page()

[<CompiledName("start")>]
let start () : unit = Gfx.init "gfx"

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = page.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    let evt =
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p
    page.Input evt |> ignore

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = page.Input(Scroll(Vec2.create (float32 dx) (float32 dy))) |> ignore

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    page.Input(if kind = 0 then KeyDown key else KeyUp key) |> ignore

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = page.Frame nowMs

// ── what a test reads ──────────────────────────────────────────────

/// The page on show, as its place in the menu (0 is the overview).
[<CompiledName("pageIndex")>]
let pageIndex () : int = Pages.all |> List.findIndex (fun p -> p = page.App.Model.Page)

[<CompiledName("pageCount")>]
let pageCount () : int = Pages.all.Length

/// Alarms that are active, and of those the ones that wait for a person.
[<CompiledName("alarmsActive")>]
let alarmsActive () : int = (Alarms.countAll page.App.Model.Plant.Alarms).Active

[<CompiledName("alarmsWaiting")>]
let alarmsWaiting () : int = (Alarms.countAll page.App.Model.Plant.Alarms).Unacknowledged

/// The plant's own time in seconds: it advances with the clock of the page.
[<CompiledName("plantTime")>]
let plantTime () : float = page.App.Model.Plant.Time

/// How many messages the model has handled (a click that did something raises it).
[<CompiledName("version")>]
let version () : int = page.App.Version
