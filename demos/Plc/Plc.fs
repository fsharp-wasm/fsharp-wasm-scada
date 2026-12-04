module Demos.Plc

// A programmable SCADA: a soft PLC that runs IEC 61131-3 Structured Text, and a sand sorting plant that it controls.
//
// What is real here is the controller.  The text in the editor is read, checked and compiled by FSharp.Wasm.Plc (the library of fsharp-wasm-core, compiled to WebAssembly GC with
// this page), a resource runs it in scan cycles of a cyclic task, and the task is a process under the supervisor of FSharp.Wasm.Actors: a program that faults is restarted with a
// fresh state, and one that keeps faulting makes the supervisor give up, the outputs go to their safe state and the controller is FAILED until it is reset.  The plant is a model,
// not a plant: it reads the outputs of the controller (the process image: %QX0.0 …), moves, and gives back its sensors (%IW1 …).  Everything the operator of a real controller does is
// here: write a variable, force it over the program, change the program while it runs (an online change keeps the state, a timer keeps counting).
// The colours are those of the brand, read from the page (`cssVar`).

open System
open Browser.Dom
open Browser.Canvas
open Browser.Events
open Browser.Timing
open FSharp.Wasm.Plc
open FSharp.Wasm.Scada.Hmi.Draw

// ── the controller ─────────────────────────────────────────────────

let plc = SoftPlc()
/// the clock of the controller, in ms: the library has no clock of its own, so a run is the same run everywhere
let mutable now = 0.0
let mutable paused = false

// ── the field: what the operator does with his hands, and the plant ────

/// seconds that a pushbutton is still held (a momentary contact)
let mutable startHeld = 0.0
let mutable stopHeld = 0.0
/// the emergency stop is a normally closed contact: TRUE while it is released
let mutable eStopReleased = true
let mutable jammed = false

let mutable hopper = 60.0
let mutable pond = 70.0
let mutable screenSpeed = 0.0
let mutable loading = false
let mutable loaderPos = 0.0
let mutable phase = 0.0
let mutable plantTime = 0.0
/// tonnes in the bunkers of the three grades; a lorry takes a full one away
let stock : float[] = [| 12.0; 30.0; 18.0 |]

/// what the controller writes to the outside: read from the process image after each scan
type Outputs = { Screen: bool; Feeder: bool; Pump: bool; Horn: bool; Valve: float }

let idle : Outputs = { Screen = false; Feeder = false; Pump = false; Horn = false; Valve = 0.0 }
let mutable outs : Outputs = idle

let bit (v: Value option) : bool =
    match v with
    | Some (VBool x) -> x
    | _ -> false

let whole (v: Value option) : float =
    match v with
    | Some (VInt x) -> float x
    | _ -> 0.0

let readOutputs (r: Resource) : Outputs =
    { Screen = bit (r.Output "%QX0.0")
      Feeder = bit (r.Output "%QX0.1")
      Pump = bit (r.Output "%QX0.2")
      Horn = bit (r.Output "%QX0.3")
      Valve = clamp 0.0 1.0 (whole (r.Output "%QW2") / 1000.0) }

/// the current of the screen motor in 0.1 A: it runs at 30 A, and a jammed screen stalls on 70 A
let screenCurrent () : float =
    300.0 * screenSpeed + 6.0 * screenSpeed * Math.Sin(plantTime * 5.0) + (if jammed && outs.Screen then 400.0 else 0.0)

/// the sensors, as the program sees them
let writeInputs (r: Resource) : unit =
    r.SetInput("%IX0.0", VBool(startHeld > 0.0)) |> ignore
    r.SetInput("%IX0.1", VBool(stopHeld > 0.0)) |> ignore
    r.SetInput("%IX0.2", VBool eStopReleased) |> ignore
    r.SetInput("%IW1", VInt(int64 (hopper * 10.0))) |> ignore
    r.SetInput("%IW2", VInt(int64 (pond * 10.0))) |> ignore
    r.SetInput("%IW3", VInt(int64 (screenCurrent ()))) |> ignore

let stepPlant (dt: float) : unit =
    plantTime <- plantTime + dt
    screenSpeed <- clamp 0.0 1.0 (screenSpeed + (if outs.Screen then dt / 2.0 else -dt / 2.0))
    if hopper < 35.0 then loading <- true
    elif hopper > 90.0 then loading <- false
    loaderPos <- clamp 0.0 1.0 (loaderPos + (if loading then dt / 2.5 else -dt / 2.5))
    let feeding = outs.Feeder && hopper > 0.0
    hopper <- clamp 0.0 100.0 (hopper + (if loading && loaderPos > 0.8 then 9.0 * dt else 0.0) - (if feeding then 3.5 * dt else 0.0))
    pond <- clamp 0.0 100.0 (pond + (if outs.Pump then 1.8 * screenSpeed * dt else 0.0) - outs.Valve * 3.0 * dt)
    phase <- phase + (if feeding then 30.0 * dt else 0.0)
    if feeding && screenSpeed > 0.8 then
        stock.[0] <- stock.[0] + 0.35 * dt
        stock.[1] <- stock.[1] + 0.63 * dt
        stock.[2] <- stock.[2] + 0.42 * dt
        for i in 0 .. 2 do
            if stock.[i] > 60.0 then stock.[i] <- 0.0

// ── the trend: a minute of the plant ───────────────────────────────

let samples = 240
/// hopper %, pond %, screen current as % of 70 A
let history : float[] = Array.zeroCreate (samples * 3)
/// screen, feeder, pump, horn: 0 or 1
let lanes : float[] = Array.zeroCreate (samples * 4)
let mutable head = 0
let mutable filled = 0
let mutable sinceSample = 0.0

let record () : unit =
    history.[head * 3] <- hopper
    history.[head * 3 + 1] <- pond
    history.[head * 3 + 2] <- screenCurrent () / 7.0
    lanes.[head * 4] <- (if outs.Screen then 1.0 else 0.0)
    lanes.[head * 4 + 1] <- (if outs.Feeder then 1.0 else 0.0)
    lanes.[head * 4 + 2] <- (if outs.Pump then 1.0 else 0.0)
    lanes.[head * 4 + 3] <- (if outs.Horn then 1.0 else 0.0)
    head <- (head + 1) % samples
    filled <- min samples (filled + 1)

/// the n-th sample, oldest first
let slot (n: int) : int = (head - filled + n + samples) % samples

// ── the picture ────────────────────────────────────────────────────

let mutable brand : Brand = readBrand ()

let lamp (c: Context2D) (b: Brand) (x: float) (y: float) (label: string) (on: bool) (color: string) : unit =
    circle c x y 9.0
    setFillStyle c (if on then color else b.Raised)
    fill c
    setStrokeStyle c (if on then color else b.Control)
    setLineWidth c 2.0
    stroke c
    text c b label (x + 16.0) (y + 4.0) 12 b.Text "left"

/// a reading beside the part it belongs to
let reading (c: Context2D) (b: Brand) (name: string) (value: string) (x: float) (y: float) : unit =
    box c x y 124.0 40.0 8.0 b.Surface b.Control
    text c b name (x + 8.0) (y + 15.0) 11 b.Muted "left"
    text c b value (x + 8.0) (y + 33.0) 15 b.Text "left"

let pile (c: Context2D) (x: float) (tonnes: float) (color: string) : unit =
    let h = 8.0 + 62.0 * clamp 0.0 1.0 (tonnes / 60.0)
    beginPath c
    moveTo c (x - 34.0 - h * 0.3) 470.0
    lineTo c x (470.0 - h)
    lineTo c (x + 34.0 + h * 0.3) 470.0
    closePath c
    setFillStyle c color
    fill c
    setStrokeStyle c brand.Control
    setLineWidth c 2.0
    stroke c

let drawPlant (c: Context2D) (b: Brand) : unit =
    let run = if outs.Feeder then 1.0 else 0.0
    let spray = if outs.Pump then screenSpeed else 0.0
    ground c b
    // the wheel loader brings the pit run; it drives up when the hopper is low, tips, and goes back
    let lx = 10.0 + 110.0 * loaderPos
    let lift = clamp 0.0 1.0 ((loaderPos - 0.7) / 0.3)
    withState c (fun () ->
        translate c lx 420.0
        box c 0.0 20.0 64.0 24.0 6.0 b.Accent b.Accent
        box c 40.0 4.0 24.0 22.0 4.0 b.Primary b.Primary
        setStrokeStyle c b.Text
        setLineWidth c 4.0
        beginPath c
        moveTo c 64.0 28.0
        lineTo c 84.0 (28.0 - 26.0 * lift)
        stroke c
        box c 80.0 (14.0 - 26.0 * lift) 24.0 16.0 3.0 b.Raised b.Control
        for wx in [ 14.0; 50.0 ] do
            circle c wx 46.0 11.0
            setFillStyle c b.Text
            fill c)
    // the hopper with its level, and the belt that takes the pit run up to the screen
    withState c (fun () ->
        beginPath c
        moveTo c 190.0 320.0
        lineTo c 290.0 320.0
        lineTo c 260.0 400.0
        lineTo c 220.0 400.0
        closePath c
        setFillStyle c b.Surface
        fill c
        clip c
        setFillStyle c b.Accent
        setGlobalAlpha c 0.7
        let fillTop = 400.0 - 80.0 * clamp 0.0 1.0 (hopper / 100.0)
        fillRect c 180.0 fillTop 120.0 (410.0 - fillTop))
    beginPath c
    moveTo c 190.0 320.0
    lineTo c 290.0 320.0
    lineTo c 260.0 400.0
    lineTo c 220.0 400.0
    closePath c
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c
    withState c (fun () ->
        translate c 262.0 396.0
        rotate c -0.7
        belt c b 0.0 0.0 260.0 14.0 phase (run > 0.0))
    // the screen shakes with its speed; the water that washes it falls from a pipe with nozzles
    let shake = 2.0 * screenSpeed * Math.Sin(plantTime * 60.0)
    setStrokeStyle c b.Control
    setLineWidth c 3.0
    beginPath c
    moveTo c 460.0 198.0
    lineTo c 640.0 198.0
    stroke c
    setStrokeStyle c b.Signal
    setLineWidth c 2.0
    for k in 0 .. 7 do
        let nx = 470.0 + 22.0 * float k
        let dy = fmod (plantTime * 140.0 + float k * 19.0) 30.0
        setGlobalAlpha c (0.2 + 0.8 * spray)
        beginPath c
        moveTo c nx (200.0 + dy)
        lineTo c nx (206.0 + dy)
        if spray > 0.05 then stroke c
    setGlobalAlpha c 1.0
    withState c (fun () ->
        translate c shake 0.0
        beginPath c
        moveTo c 460.0 252.0
        lineTo c 650.0 232.0
        lineTo c 650.0 262.0
        lineTo c 460.0 282.0
        closePath c
        setFillStyle c b.Raised
        fill c
        setStrokeStyle c b.Control
        setLineWidth c 2.0
        stroke c
        setStrokeStyle c b.Line
        for k in 1 .. 8 do
            beginPath c
            moveTo c (460.0 + 22.0 * float k) (254.0 - 2.5 * float k)
            lineTo c (460.0 + 22.0 * float k) (280.0 - 2.5 * float k)
            stroke c)
    // the three grades fall into their bunkers
    for k in 0 .. 2 do
        let px = 700.0 + 90.0 * float k
        setStrokeStyle c b.Muted
        setLineWidth c 3.0
        beginPath c
        moveTo c (560.0 + 55.0 * float k) (270.0 - 4.0 * float k)
        lineTo c px 380.0
        stroke c
    pile c 700.0 stock.[0] b.Line
    pile c 790.0 stock.[1] b.Surface
    pile c 880.0 stock.[2] b.Raised
    // the pond for the slurry, the pipe that brings it, and the drain valve with the pipe behind it
    setStrokeStyle c b.Muted
    setLineWidth c 3.0
    setLineDash c [ 8.0; 6.0 ]
    setLineDashOffset c (-(plantTime * 40.0 * spray))
    beginPath c
    moveTo c 485.0 276.0
    lineTo c 420.0 380.0
    lineTo c 385.0 430.0
    stroke c
    setLineDash c []
    tank c b plantTime 330.0 428.0 110.0 42.0 (pond / 100.0) b.Muted
    setStrokeStyle c b.Control
    setLineWidth c 4.0
    beginPath c
    moveTo c 440.0 452.0
    lineTo c 470.0 452.0
    stroke c
    // the valve: two triangles, the gap says how far it is open
    let gap = 3.0 + 7.0 * outs.Valve
    for side in [ -1.0; 1.0 ] do
        beginPath c
        moveTo c (470.0 + side * gap) 452.0
        lineTo c (470.0 + side * (gap + 14.0)) 442.0
        lineTo c (470.0 + side * (gap + 14.0)) 462.0
        closePath c
        setFillStyle c (if outs.Valve > 0.02 then b.Signal else b.Raised)
        fill c
        setStrokeStyle c b.Control
        setLineWidth c 2.0
        stroke c
    setStrokeStyle c b.Signal
    setLineWidth c 3.0
    setLineDash c [ 6.0; 5.0 ]
    setLineDashOffset c (-(plantTime * 50.0))
    beginPath c
    moveTo c 500.0 452.0
    lineTo c 560.0 452.0
    if outs.Valve > 0.05 then stroke c
    setLineDash c []
    text c b "loader" 70.0 492.0 12 b.Muted "center"
    text c b "hopper" 240.0 492.0 12 b.Muted "center"
    text c b "pond" 385.0 492.0 12 b.Muted "center"
    text c b "screen" 555.0 310.0 12 b.Muted "center"
    text c b "0/2" 700.0 492.0 12 b.Muted "center"
    text c b "2/8" 790.0 492.0 12 b.Muted "center"
    text c b "8/16" 880.0 492.0 12 b.Muted "center"
    reading c b "Hopper" (fmt 0 hopper + " %") 150.0 262.0
    reading c b "Screen current" (fmt 1 (screenCurrent () / 10.0) + " A") 420.0 140.0
    reading c b "Pond" (fmt 0 pond + " %") 330.0 380.0
    reading c b "Drain valve" (fmt 0 (outs.Valve * 100.0) + " % open") 470.0 400.0
    // the lamps are the outputs of the controller, in the words of the program
    lamp c b 40.0 168.0 "screenMotor" outs.Screen b.Success
    lamp c b 40.0 192.0 "feeder" outs.Feeder b.Success
    lamp c b 40.0 216.0 "washPump" outs.Pump b.Success
    lamp c b 40.0 240.0 "horn" outs.Horn b.Danger
    lamp c b 40.0 264.0 "eStopOk" eStopReleased b.Success

let banner (c: Context2D) (b: Brand) : unit =
    let line =
        match plc.Mode with
        | Failed -> Some("FAILED: " + plc.Why)
        | Stopped -> Some "STOP: the tasks do not run, the outputs keep what they have"
        | Running -> if jammed && outs.Screen then Some "the screen is jammed" else None
    match line with
    | Some s ->
        let color = if plc.Mode = Failed then b.Danger else b.Warning
        box c 20.0 14.0 920.0 34.0 17.0 b.Surface color
        text c b s 480.0 36.0 14 b.Text "center"
    | None -> ()

let drawTrend (c: Context2D) (b: Brand) : unit =
    let left = 100.0
    let plotW = 840.0
    setFillStyle c b.Page
    fillRect c 0.0 0.0 960.0 190.0
    // the grid: 0, 50 and 100 %
    setLineWidth c 1.0
    for pct in [ 0.0; 50.0; 100.0 ] do
        let y = 126.0 - 1.12 * pct
        setStrokeStyle c b.Line
        beginPath c
        moveTo c left y
        lineTo c (left + plotW) y
        stroke c
        text c b (fmt 0 pct + " %") (left - 8.0) (y + 4.0) 11 b.Muted "right"
    let series (k: int) (color: string) : unit =
        if filled > 1 then
            setStrokeStyle c color
            setLineWidth c 2.0
            beginPath c
            for n in 0 .. filled - 1 do
                let x = left + plotW * float n / float (samples - 1)
                let y = 126.0 - 1.12 * clamp 0.0 100.0 history.[slot n * 3 + k]
                if n = 0 then moveTo c x y else lineTo c x y
            stroke c
    series 0 b.Accent
    series 1 b.Signal
    series 2 b.Primary
    // the lanes of the outputs
    let lane (k: int) (label: string) (color: string) : unit =
        let y = 140.0 + 12.0 * float k
        text c b label (left - 8.0) (y + 9.0) 11 b.Muted "right"
        setFillStyle c color
        for n in 0 .. filled - 1 do
            if lanes.[slot n * 4 + k] > 0.5 then
                fillRect c (left + plotW * float n / float (samples - 1)) y (plotW / float (samples - 1) + 1.0) 9.0
    lane 0 "screen" b.Primary
    lane 1 "feeder" b.Accent
    lane 2 "pump" b.Signal
    lane 3 "horn" b.Danger
    // the legend
    text c b "hopper" (left + 6.0) 12.0 11 b.Accent "left"
    text c b "pond" (left + 66.0) 12.0 11 b.Signal "left"
    text c b "screen current (100 % = 70 A)" (left + 118.0) 12.0 11 b.Primary "left"
    text c b "a minute of the plant" (left + plotW) 12.0 11 b.Muted "right"

// ── the page ───────────────────────────────────────────────────────

let el (id: string) : Element = Element.ofId id

let esc (s: string) : string = s.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;").Replace("\"", "&quot;")

let mutable original = ""
let mutable pickerKey = ""

let modeText () : string =
    match plc.Mode with
    | Running -> "RUN"
    | Stopped -> "STOP"
    | Failed -> "FAILED"

let renderController () : unit =
    let mode = modeText ()
    setHtml (el "mode") ("<span class=\"pill " + (match plc.Mode with Running -> "" | Stopped -> "warn" | Failed -> "alarm") + "\">" + mode + "</span>")
    let scans =
        match plc.Resource with
        | Some r ->
            r.Tasks
            |> Array.map (fun t -> esc t.Def.Name + ": " + string t.Runs + " scans, " + string t.Overruns + " overruns, longest " + string t.MaxSteps + " steps"
                                   + (match t.Fault with Some f -> ", faulted (" + esc f + ")" | None -> ""))
            |> List.ofArray
        | None -> [ "no program" ]
    setHtml (el "tasks") (String.concat "" (scans |> List.map (fun s -> "<li>" + s + "</li>")))
    let lines =
        plc.Events
        |> Array.rev
        |> Array.truncate 8
        |> Array.map (fun (t, text) -> "<li>" + fmt 1 (float t / 1000.0) + " s &nbsp; " + esc text + "</li>")
        |> List.ofArray
    setHtml (el "log") (String.concat "" lines)
    setText (el "why") (if plc.Mode = Failed then "The supervisor gave up: " + plc.Why + ". Reset, fix the program, download, run." else "")

let renderTags () : unit =
    match plc.Resource with
    | None -> setHtml (el "tags") ""
    | Some r ->
        let tags = r.Tags 64 |> List.ofArray
        let row (tg: Tag) : string =
            "<tr><th scope=\"row\">" + esc tg.Path + "</th><td>" + esc tg.Type + "</td><td class=\"num\">" + esc tg.Text + "</td><td>"
            + (if tg.Forced then "<span class=\"pill warn\">forced</span>" else esc tg.Address) + "</td></tr>"
        setHtml (el "tags") (String.concat "" (tags |> List.map row))
        // the picker of the forcing form lists what there is, and is built again only when that changes (a rebuilt list loses the choice)
        let key = String.concat "," (tags |> List.map (fun tg -> tg.Path))
        if key <> pickerKey then
            let chosen = getValue (el "tag")
            setHtml (el "tag") (String.concat "" (tags |> List.map (fun tg -> "<option value=\"" + esc tg.Path + "\">" + esc tg.Path + "</option>")))
            if chosen <> "" then setValue (el "tag") chosen
            pickerKey <- key

let say (id: string) (text: string) : unit = setText (el id) text

let download () : unit =
    match plc.Download(getValue (el "source"), int64 now) with
    | Ok () ->
        setHtml (el "problems") ""
        say "verdict" (if plc.Mode = Running then "Downloaded: an online change, the state is kept." else "Downloaded. Press Run.")
    | Error problems ->
        say "verdict" (string problems.Length + (if problems.Length = 1 then " mistake: nothing was changed." else " mistakes: nothing was changed."))
        setHtml (el "problems") (String.concat "" (problems |> List.map (fun d -> "<li><code>" + string d.Pos.Line + ":" + string d.Pos.Col + "</code> " + esc d.Message + "</li>")))
    renderController ()
    renderTags ()

/// a division by zero in the last line of the program: the task faults at every scan
let faultLine = "    drainValve := drainValve / (hopper - hopper);   (* a division by zero *)\n"

let insertFault () : unit =
    let text = getValue (el "source")
    if text.IndexOf("division by zero") < 0 then setValue (el "source") (text.Replace("END_PROGRAM", faultLine + "END_PROGRAM"))
    say "verdict" "A fault is in the text. Press Download: the task faults, is restarted, faults again, and the supervisor gives up."

let operate (action: Resource -> string -> string -> Result<unit, string>) (done_: string -> string -> string) : unit =
    match plc.Resource with
    | None -> say "forceMsg" "Nothing is loaded."
    | Some r ->
        let path = getValue (el "tag")
        let text = (getValue (el "value")).Trim()
        match action r path text with
        | Ok () -> say "forceMsg" (done_ path text)
        | Error m -> say "forceMsg" m
    renderTags ()

let step (dt: float) : unit =
    startHeld <- max 0.0 (startHeld - dt)
    stopHeld <- max 0.0 (stopHeld - dt)
    stepPlant dt
    now <- now + dt * 1000.0
    match plc.Resource with
    | Some r ->
        writeInputs r
        plc.Tick(int64 now)
        outs <- readOutputs r
    | None -> outs <- idle
    sinceSample <- sinceSample + dt
    if sinceSample >= 0.25 then
        sinceSample <- 0.0
        record ()

let mutable last = 0.0
let mutable sinceTable = 1.0
let mutable sinceBrand = 0.0

let rec frame () : unit =
    let nowMs = highNow ()
    let dt = clamp 0.0 0.1 ((nowMs - last) / 1000.0)
    last <- nowMs
    if not paused then step dt
    sinceTable <- sinceTable + dt
    sinceBrand <- sinceBrand + dt
    if sinceBrand > 1.0 then
        brand <- readBrand ()
        sinceBrand <- 0.0
    let c = getContext (el "plant")
    withState c (fun () ->
        translate c 0.0 (-top)
        drawPlant c brand)
    banner c brand
    drawTrend (getContext (el "trend")) brand
    if sinceTable > 0.4 then
        renderController ()
        renderTags ()
        sinceTable <- 0.0
    requestAnimationFrame frame |> ignore

let press (id: string) (on: bool) : unit =
    setAttr (el id) "aria-pressed" (if on then "true" else "false")

let start () : unit =
    original <- getValue (el "source")
    onClick (el "start") (fun () -> startHeld <- 0.4)
    onClick (el "stop") (fun () -> stopHeld <- 0.4)
    onClick (el "estop") (fun () ->
        eStopReleased <- not eStopReleased
        press "estop" (not eStopReleased)
        setText (el "estop") (if eStopReleased then "Press the emergency stop" else "Release the emergency stop"))
    onClick (el "jam") (fun () ->
        jammed <- not jammed
        press "jam" jammed
        setText (el "jam") (if jammed then "Clear the jam" else "Jam the screen"))
    onClick (el "run") (fun () -> plc.Run(int64 now))
    onClick (el "halt") (fun () -> plc.Stop(int64 now))
    onClick (el "reset") (fun () -> plc.Reset(int64 now))
    onClick (el "download") download
    onClick (el "fault") insertFault
    onClick (el "original") (fun () ->
        setValue (el "source") original
        say "verdict" "The original program is in the editor. Press Download.")
    onClick (el "write") (fun () -> operate (fun r p v -> r.WriteText(p, v)) (fun p v -> p + " := " + v))
    onClick (el "force") (fun () -> operate (fun r p v -> r.ForceText(p, v)) (fun p v -> p + " is forced to " + v))
    onClick (el "release") (fun () -> operate (fun r p _ -> r.Unforce p; Ok()) (fun p _ -> p + " is released"))
    onClick (el "releaseAll") (fun () -> operate (fun r _ _ -> r.UnforceAll(); Ok()) (fun _ _ -> "every force is released"))
    onClick (el "pause") (fun () ->
        paused <- not paused
        setText (el "pause") (if paused then "Resume" else "Pause")
        press "pause" paused)
    download ()
    plc.Run(int64 now)
    last <- highNow ()
    renderController ()
    renderTags ()
    requestAnimationFrame frame |> ignore
