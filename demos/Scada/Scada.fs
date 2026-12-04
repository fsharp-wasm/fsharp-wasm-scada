module Demos.Scada

// A control room for four plants, drawn from F#: an ore crushing circuit, a corrugated board line, a bottle washing and filling line and a sand sorting plant.
//
// What is real here is the part a SCADA is for.  Every tag has limits; FSharp.Wasm.Telemetry watches them (deadband, delay, and the life of an alarm as ISA-18.2 has it:
// raised, acknowledged, returned, cleared).  The process is a model, not a plant: each value is a function of the time and of a fault that begins now and then (or when
// the button says so); the picture follows the values, so that a jam shows as a belt that stops and a motor that draws more current.
// The colours are those of the brand, read from the page (`cssVar`): the page's theme is the demo's theme.

open System
open Browser.Dom
open Browser.Canvas
open Browser.Events
open Browser.Timing
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Hmi.Draw

// ── tags ───────────────────────────────────────────────────────────

type TagDef = { Name: string; Unit: string; Decimals: int; Limits: Limits }

let limits (lowLow: float option) (low: float option) (high: float option) (highHigh: float option) : Limits =
    { LowLow = lowLow; Low = low; High = high; HighHigh = highHigh; Deadband = 1.0; Delay = 1.0 }

type Plant =
    | Mining
    | Board
    | Bottling
    | Sand

let plantName (p: Plant) : string =
    match p with
    | Mining -> "Ore crushing circuit"
    | Board -> "Corrugated board line"
    | Bottling -> "Bottle washing and filling"
    | Sand -> "Sand sorting plant"

let tagsOf (p: Plant) : TagDef[] =
    match p with
    | Mining ->
        [| { Name = "Hopper level"; Unit = "%"; Decimals = 0; Limits = { limits None None (Some 85.0) (Some 95.0) with Deadband = 2.0 } }
           { Name = "Crusher current"; Unit = "A"; Decimals = 0; Limits = { limits None None (Some 410.0) (Some 470.0) with Deadband = 8.0 } }
           { Name = "Belt speed"; Unit = "m/s"; Decimals = 1; Limits = { limits (Some 0.5) (Some 1.5) None None with Deadband = 0.2 } }
           { Name = "Belt load"; Unit = "t/h"; Decimals = 0; Limits = { limits None None (Some 950.0) None with Deadband = 20.0 } }
           { Name = "Stockpile"; Unit = "kt"; Decimals = 1; Limits = Limits.none } |]
    | Board ->
        [| { Name = "Line speed"; Unit = "m/min"; Decimals = 0; Limits = { limits (Some 120.0) (Some 220.0) None None with Deadband = 6.0 } }
           { Name = "Steam pressure"; Unit = "bar"; Decimals = 1; Limits = { limits (Some 6.0) (Some 8.0) None None with Deadband = 0.3 } }
           { Name = "Hot plate"; Unit = "°C"; Decimals = 0; Limits = { limits (Some 140.0) (Some 155.0) (Some 185.0) None with Deadband = 3.0 } }
           { Name = "Glue"; Unit = "°C"; Decimals = 1; Limits = { limits None None (Some 42.0) None with Deadband = 0.5 } }
           { Name = "Sheets on the stack"; Unit = ""; Decimals = 0; Limits = Limits.none } |]
    | Bottling ->
        [| { Name = "Line speed"; Unit = "bottles/min"; Decimals = 0; Limits = { limits None (Some 300.0) None None with Deadband = 10.0 } }
           { Name = "Lye bath"; Unit = "°C"; Decimals = 0; Limits = { limits (Some 70.0) (Some 76.0) None None with Deadband = 1.0 } }
           { Name = "Lye strength"; Unit = "%"; Decimals = 2; Limits = { limits None (Some 1.5) None None with Deadband = 0.05 } }
           { Name = "Filler tank"; Unit = "%"; Decimals = 0; Limits = { limits (Some 12.0) (Some 25.0) None None with Deadband = 2.0 } }
           { Name = "Rejects"; Unit = ""; Decimals = 0; Limits = Limits.none } |]
    | Sand ->
        [| { Name = "Feed rate"; Unit = "t/h"; Decimals = 0; Limits = { limits (Some 80.0) (Some 150.0) None None with Deadband = 8.0 } }
           { Name = "Screen current"; Unit = "A"; Decimals = 0; Limits = { limits None None (Some 48.0) (Some 55.0) with Deadband = 2.0 } }
           { Name = "Wash water"; Unit = "m³/h"; Decimals = 0; Limits = { limits (Some 90.0) (Some 120.0) None None with Deadband = 5.0 } }
           { Name = "Settling pond"; Unit = "%"; Decimals = 0; Limits = { limits None None (Some 80.0) (Some 92.0) with Deadband = 3.0 } }
           { Name = "Sand stock 0/2"; Unit = "t"; Decimals = 0; Limits = Limits.none } |]

// ── the process: values from time and fault ────────────────────────

/// How far the fault has come, 0 to 1: it builds up in 6 s, holds for 12, and is gone 12 s later.
let envelope (since: float) : float =
    if since < 0.0 then 0.0
    elif since < 6.0 then since / 6.0
    elif since < 18.0 then 1.0
    elif since < 30.0 then 1.0 - (since - 18.0) / 12.0
    else 0.0

let mutable plant = Mining
let mutable t = 0.0
/// when the last fault began (s of the plant's time)
let mutable faultAt = 14.0
let mutable counter = 0.0
let mutable values : float[] = Array.zeroCreate 5
let mutable alarms : State[] = Array.create 5 Alarm.initial
let mutable log : string list = []
let mutable brand : Brand = readBrand ()
let mutable paused = false

let fault () : float = envelope (t - faultAt)
let faultBefore (seconds: float) : float = envelope (t - seconds - faultAt)

/// what a jam does: nothing at first, and then more and more
let jam (f: float) : float = step01 ((f - 0.5) / 0.5)

let compute (p: Plant) (dt: float) : unit =
    let f = fault ()
    match p with
    | Mining ->
        let current = 330.0 + 20.0 * Math.Sin(0.9 * t) + 9.0 * Math.Sin(2.7 * t) + 150.0 * f
        let speed = 2.4 - 2.2 * jam f
        let load = 780.0 + 60.0 * Math.Sin(0.4 * t) - 700.0 * jam f
        counter <- counter + load / 3600.0 * dt / 1000.0 * 60.0
        if counter > 40.0 then counter <- 12.0
        values.[0] <- clamp 0.0 100.0 (55.0 + 18.0 * Math.Sin(0.17 * t) + 40.0 * f)
        values.[1] <- current
        values.[2] <- speed
        values.[3] <- load
        values.[4] <- 12.0 + counter
    | Board ->
        let speed = 300.0 + 8.0 * Math.Sin(0.3 * t) - 160.0 * jam f
        counter <- counter + speed / 2.4 / 60.0 * dt
        if counter >= 500.0 then counter <- 0.0
        values.[0] <- speed
        values.[1] <- 11.0 + 0.3 * Math.Sin(0.7 * t) - 5.5 * f
        values.[2] <- 172.0 + 3.0 * Math.Sin(0.5 * t) - 40.0 * faultBefore 6.0
        values.[3] <- 38.0 + 0.6 * Math.Sin(0.2 * t)
        values.[4] <- Math.Floor counter
    | Bottling ->
        let speed = max 0.0 (480.0 + 10.0 * Math.Sin(0.3 * t) - 480.0 * step01 ((f - 0.7) / 0.3))
        counter <- counter + (0.4 + 6.0 * f) / 60.0 * dt
        values.[0] <- speed
        values.[1] <- 82.0 + 0.8 * Math.Sin(0.5 * t) - 14.0 * f
        values.[2] <- 2.2 + 0.05 * Math.Sin(0.3 * t) - 0.9 * f
        values.[3] <- 62.0 + 12.0 * Math.Sin(0.12 * t) - 45.0 * f
        values.[4] <- Math.Floor counter

    | Sand ->
        // a fault here is a screen that blinds with wet clay: the water falls short, the screen draws more, the feed is stopped, the pond fills up
        let feed = 240.0 + 12.0 * Math.Sin(0.5 * t) - 180.0 * step01 ((f - 0.6) / 0.4)
        counter <- counter + feed * 0.4 / 3600.0 * dt * 60.0
        if counter > 3000.0 then counter <- 1200.0
        values.[0] <- feed
        values.[1] <- 38.0 + 3.0 * Math.Sin(1.1 * t) + 2.0 * Math.Sin(3.1 * t) + 20.0 * f
        values.[2] <- 180.0 + 6.0 * Math.Sin(0.4 * t) - 105.0 * f
        values.[3] <- 45.0 + 5.0 * Math.Sin(0.2 * t) + 50.0 * faultBefore 4.0
        values.[4] <- Math.Floor counter

let kindText (k: EventKind) : string =
    match k with
    | Raised -> "raised"
    | Escalated -> "escalated"
    | Eased -> "eased"
    | Returned -> "back to normal"
    | Cleared -> "cleared"
    | Acknowledged -> "acknowledged"

let levelText (l: Level) : string =
    match l with
    | Normal -> "normal"
    | Low -> "low"
    | LowLow -> "low low"
    | High -> "high"
    | HighHigh -> "high high"
    | Fault -> "fault"

let note (line: string) : unit =
    let all = line :: log
    log <- (if List.length all > 8 then List.take 8 all else all)

/// one step of the clock: the process, then the alarm of every tag
let tick (dt: float) : unit =
    t <- t + dt
    if t - faultAt > 75.0 then faultAt <- t
    compute plant dt
    let defs = tagsOf plant
    for i in 0 .. defs.Length - 1 do
        let state, events = Alarm.step defs.[i].Limits alarms.[i] { Time = t; Value = values.[i]; Quality = Good }
        alarms.[i] <- state
        for e in events do
            note (clock e.Time + "  " + defs.[i].Name + " " + kindText e.Kind + (if e.Kind = Acknowledged then "" else " (" + levelText e.Level + ")"))

let acknowledgeAll () : unit =
    let defs = tagsOf plant
    for i in 0 .. defs.Length - 1 do
        if Alarm.needsAttention alarms.[i] then
            let state, events = Alarm.acknowledge t alarms.[i]
            alarms.[i] <- state
            for e in events do note (clock e.Time + "  " + defs.[i].Name + " " + kindText e.Kind)

let select (p: Plant) : unit =
    plant <- p
    t <- 0.0
    faultAt <- 14.0
    counter <- (match p with Mining -> 0.0 | Board -> 120.0 | Bottling -> 14.0 | Sand -> 1800.0)
    alarms <- Array.create 5 Alarm.initial
    log <- []
    brand <- readBrand ()
    compute p 0.0

// ── drawing ────────────────────────────────────────────────────────

/// the colour of a tag: what its alarm says, and an alarm that nobody has acknowledged blinks
let toneColor (b: Brand) (s: State) : string =
    match s.Level with
    | Normal -> b.Success
    | Low | High -> b.Warning
    | LowLow | HighHigh -> b.Danger
    | Fault -> b.Muted

let blinks (s: State) : bool = Alarm.needsAttention s && (int (t * 2.0)) % 2 = 0

/// a reading next to the part of the plant that it belongs to: the name, the value, and the tone of its alarm
let reading (c: Context2D) (b: Brand) (i: int) (x: float) (y: float) : unit =
    let def = (tagsOf plant).[i]
    let s = alarms.[i]
    let tone = toneColor b s
    let w = 130.0
    let ground = if blinks s then tone else b.Surface
    let ink = if blinks s then b.OnPrimary else b.Text
    box c x y w 40.0 8.0 ground tone
    text c b def.Name (x + 8.0) (y + 15.0) 11 (if blinks s then b.OnPrimary else b.Muted) "left"
    text c b (fmt def.Decimals values.[i] + " " + def.Unit) (x + 8.0) (y + 33.0) 15 ink "left"


let drawMining (c: Context2D) (b: Brand) : unit =
    let f = fault ()
    let speed = values.[2]
    ground c b
    // the truck drives in, tips its bed over the hopper, and drives out again
    let cycle = fmod (t * 0.1) 1.0
    let truckX = -150.0 + cycle * 560.0
    let tip = clamp 0.0 1.0 (1.0 - Math.Abs(truckX - 150.0) / 60.0)
    withState c (fun () ->
        translate c truckX 410.0
        box c 0.0 20.0 70.0 36.0 6.0 b.Primary b.Primary
        box c 70.0 8.0 34.0 48.0 6.0 b.Accent b.Accent
        withState c (fun () ->
            translate c 0.0 20.0
            rotate c (-0.55 * tip)
            box c -4.0 -34.0 76.0 34.0 4.0 b.Raised b.Control
            setFillStyle c b.Muted
            fillRect c 4.0 -26.0 60.0 (22.0 * (1.0 - tip))
        )
        for wx in [ 18.0; 52.0; 88.0 ] do
            circle c wx 58.0 10.0
            setFillStyle c b.Text
            fill c)
    // the hopper, filled to its level, and the feeder under it
    withState c (fun () ->
        beginPath c
        moveTo c 200.0 250.0
        lineTo c 360.0 250.0
        lineTo c 320.0 370.0
        lineTo c 240.0 370.0
        closePath c
        setFillStyle c b.Surface
        fill c
        clip c
        setFillStyle c b.Muted
        setGlobalAlpha c 0.55
        let level = values.[0] / 100.0
        fillRect c 200.0 (370.0 - 120.0 * level) 160.0 (120.0 * level))
    beginPath c
    moveTo c 200.0 250.0
    lineTo c 360.0 250.0
    lineTo c 320.0 370.0
    lineTo c 240.0 370.0
    closePath c
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c
    belt c b 240.0 372.0 150.0 14.0 (t * 30.0 * speed / 2.4) true
    // the jaw crusher: the jaw works, and it shakes more as it draws more current
    let shake = Math.Sin(t * 14.0) * (1.0 + 2.0 * f)
    withState c (fun () ->
        translate c (420.0 + shake) 330.0
        box c 0.0 0.0 90.0 90.0 8.0 b.Surface b.Control
        beginPath c
        moveTo c 14.0 14.0
        lineTo c 76.0 14.0
        lineTo c (44.0 + 10.0 * Math.Sin(t * 9.0)) 76.0
        closePath c
        setFillStyle c (toneColor b alarms.[1])
        setGlobalAlpha c 0.8
        fill c)
    text c b "jaw crusher" 465.0 438.0 12 b.Muted "center"
    // the conveyor up to the stockpile
    withState c (fun () ->
        translate c 520.0 392.0
        rotate c -0.43
        belt c b 0.0 0.0 330.0 14.0 (t * 30.0 * speed / 2.4) (speed > 0.3))
    // the stockpile grows with what has been carried
    let pile = (values.[4] - 12.0) / 28.0
    beginPath c
    moveTo c 760.0 470.0
    lineTo c (840.0 + 20.0 * pile) (330.0 - 90.0 * pile)
    lineTo c 940.0 470.0
    closePath c
    setFillStyle c b.Raised
    fill c
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c
    reading c b 0 120.0 196.0
    reading c b 1 396.0 276.0
    reading c b 2 560.0 336.0
    reading c b 3 690.0 196.0
    reading c b 4 800.0 270.0

let drawBoard (c: Context2D) (b: Brand) : unit =
    let speed = values.[0]
    let run = speed / 300.0
    let travel = t * 60.0 * run
    ground c b
    // three reels of paper, turning; the paper runs on to the single facer
    for k in 0 .. 2 do
        let cx = 70.0 + 80.0 * float k
        roll c b cx 380.0 40.0 (t * 2.0 * run) b.Raised
        circle c cx 380.0 14.0
        setFillStyle c b.Control
        fill c
        setStrokeStyle c (if k = 1 then b.Signal else b.Primary)
        setLineWidth c 3.0
        setLineDash c [ 8.0; 6.0 ]
        setLineDashOffset c (-travel)
        beginPath c
        moveTo c (cx + 40.0) 380.0
        lineTo c (cx + 40.0) (300.0 - 20.0 * float k)
        lineTo c 330.0 (300.0 - 20.0 * float k)
        stroke c
        setLineDash c []
    // the single facer: two toothed rolls
    box c 330.0 250.0 150.0 120.0 10.0 b.Surface b.Control
    roll c b 380.0 310.0 28.0 (t * 3.0 * run) b.Raised
    roll c b 430.0 310.0 28.0 (-t * 3.0 * run) b.Raised
    text c b "single facer" 405.0 392.0 12 b.Muted "center"
    // the double backer with its hot plates: warm when the plate is warm
    let heat = step01 ((values.[2] - 140.0) / 40.0)
    box c 500.0 270.0 260.0 80.0 10.0 b.Surface b.Control
    for k in 0 .. 7 do
        let hx = 512.0 + 31.0 * float k
        box c hx 280.0 24.0 60.0 4.0 b.Raised b.Line
        setFillStyle c (if values.[2] > 185.0 then b.Danger else b.Warning)
        setGlobalAlpha c (0.15 + 0.55 * heat * (0.8 + 0.2 * Math.Sin(t * 2.0 + float k)))
        fillRect c hx 280.0 24.0 60.0
        setGlobalAlpha c 1.0
    // the board itself, running through
    setStrokeStyle c b.Text
    setLineWidth c 4.0
    setLineDash c [ 14.0; 8.0 ]
    setLineDashOffset c (-travel)
    beginPath c
    moveTo c 480.0 310.0
    lineTo c 810.0 310.0
    stroke c
    setLineDash c []
    // the cross cutter: the blade comes down in time with the sheets
    let blade = Math.Abs(Math.Sin(t * 2.2 * run)) * 18.0
    box c 800.0 250.0 36.0 120.0 6.0 b.Surface b.Control
    box c 806.0 258.0 24.0 (10.0 + blade) 3.0 b.Primary b.Primary
    // the stack: it grows with the sheets, up to a pallet
    let sheets = values.[4]
    let stackH = 4.0 + 70.0 * sheets / 500.0
    box c 860.0 (466.0 - 8.0) 80.0 8.0 3.0 b.Control b.Control
    box c 866.0 (466.0 - 8.0 - stackH) 68.0 stackH 2.0 b.Raised b.Control
    text c b "stack" 900.0 448.0 12 b.Muted "center"
    reading c b 0 70.0 196.0
    reading c b 1 330.0 196.0
    reading c b 2 560.0 196.0
    reading c b 3 560.0 372.0
    reading c b 4 810.0 196.0

let bottle (c: Context2D) (b: Brand) (x: float) (y: float) (color: string) : unit =
    box c (x - 7.0) (y - 14.0) 14.0 30.0 4.0 color b.Control
    box c (x - 3.0) (y - 24.0) 6.0 12.0 2.0 color b.Control

let drawBottling (c: Context2D) (b: Brand) : unit =
    let speed = values.[0]
    let run = speed / 480.0
    let phase = t * 70.0 * run
    ground c b
    // the belt through the whole line, with its bottles
    belt c b 30.0 440.0 900.0 14.0 phase false
    for k in 0 .. 22 do
        let bx = 40.0 + fmod (float k * 40.0 + phase) 880.0
        let atFiller = bx > 480.0 && bx < 640.0
        // a bottle that has been through the washer is clean: the glass takes the signal colour
        let clean = bx > 350.0
        bottle c b bx 424.0 (if atFiller then b.Signal elif clean then b.Surface else b.Line)
    // the washer: a box with a lye bath, spray, and a lamp for its temperature
    box c 180.0 250.0 180.0 170.0 10.0 b.Surface b.Control
    tank c b t 190.0 350.0 160.0 60.0 (values.[1] / 100.0) b.Signal
    setStrokeStyle c b.Signal
    setLineWidth c 2.0
    for k in 0 .. 5 do
        let sx = 200.0 + 28.0 * float k
        let dropY = fmod (t * 120.0 + float k * 23.0) 70.0
        beginPath c
        moveTo c sx (290.0 + dropY)
        lineTo c sx (298.0 + dropY)
        stroke c
    text c b "washer" 270.0 492.0 12 b.Muted "center"
    // the filler: a carousel with a tank above it
    tank c b t 520.0 180.0 90.0 70.0 (values.[3] / 100.0) b.Primary
    let carousel = t * 1.4 * run
    circle c 565.0 340.0 70.0
    setFillStyle c b.Surface
    fill c
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c
    for k in 0 .. 7 do
        let a = carousel + float k * Math.PI / 4.0
        bottle c b (565.0 + 54.0 * Math.Cos a) (340.0 + 54.0 * Math.Sin a + 6.0) b.Signal
    text c b "filler" 565.0 492.0 12 b.Muted "center"
    // the capper and the labeller: they work in time with the line
    let stroke1 = Math.Abs(Math.Sin(t * 3.0 * run))
    box c 690.0 330.0 70.0 90.0 8.0 b.Surface b.Control
    box c 712.0 (336.0 + 20.0 * stroke1) 26.0 14.0 3.0 b.Primary b.Primary
    text c b "capper" 725.0 492.0 12 b.Muted "center"
    box c 790.0 330.0 70.0 90.0 8.0 b.Surface b.Control
    roll c b 825.0 375.0 22.0 (t * 2.0 * run) b.Raised
    text c b "labeller" 825.0 492.0 12 b.Muted "center"
    reading c b 0 40.0 196.0
    reading c b 1 190.0 196.0
    reading c b 2 190.0 144.0
    reading c b 3 640.0 196.0
    reading c b 4 800.0 270.0

let drawSand (c: Context2D) (b: Brand) : unit =
    let feed = values.[0]
    let run = feed / 240.0
    let spray = clamp 0.0 1.0 (values.[2] / 180.0)
    ground c b
    // the wheel loader brings the pit run: it drives up to the hopper, lifts its bucket, tips it, and goes back
    let cycle = fmod (t * 0.08) 1.0
    let lx = 10.0 + 110.0 * (0.5 - 0.5 * Math.Cos(cycle * 2.0 * Math.PI))
    let lift = clamp 0.0 1.0 ((0.5 - Math.Abs(cycle - 0.5)) * 4.0 - 0.3)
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
    // the hopper, and the belt that takes the pit run up to the screen
    beginPath c
    moveTo c 190.0 320.0
    lineTo c 290.0 320.0
    lineTo c 260.0 400.0
    lineTo c 220.0 400.0
    closePath c
    setFillStyle c b.Surface
    fill c
    setStrokeStyle c b.Control
    setLineWidth c 2.0
    stroke c
    withState c (fun () ->
        translate c 262.0 396.0
        rotate c -0.7
        belt c b 0.0 0.0 260.0 14.0 (t * 30.0 * run) (feed > 5.0))
    // the water that washes the screen: a pipe with nozzles; the less water, the thinner the spray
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
        let dy = fmod (t * 140.0 + float k * 19.0) 30.0
        setGlobalAlpha c (0.2 + 0.8 * spray)
        beginPath c
        moveTo c nx (204.0 + dy)
        lineTo c nx (211.0 + dy)
        stroke c
    setGlobalAlpha c 1.0
    // the vibrating screen with its two decks: it shakes with the feed, and its frame takes the colour of the alarm of its motor
    let sx = Math.Sin(t * 26.0) * 2.0 * (0.4 + 0.6 * run)
    let sy = Math.Cos(t * 26.0) * 1.5 * (0.4 + 0.6 * run)
    withState c (fun () ->
        translate c (545.0 + sx) (252.0 + sy)
        rotate c 0.12
        box c -120.0 -16.0 240.0 32.0 6.0 b.Surface (toneColor b alarms.[1])
        setStrokeStyle c b.Line
        setLineWidth c 2.0
        beginPath c
        moveTo c -112.0 -4.0
        lineTo c 112.0 -4.0
        stroke c
        beginPath c
        moveTo c -112.0 6.0
        lineTo c 112.0 6.0
        stroke c)
    // what falls through: oversize to the gravel pile, grit to its belt, sand and water to the sand belt, and the slurry to the pond
    setFillStyle c b.Muted
    for k in 0 .. 3 do
        let fy = 276.0 + fmod (t * 110.0 + float k * 45.0) 140.0
        circle c (668.0 + 0.4 * (fy - 276.0)) fy 4.0
        fill c
    belt c b 590.0 336.0 230.0 14.0 (t * 30.0 * run) (feed > 5.0)
    belt c b 470.0 398.0 410.0 14.0 (t * 30.0 * run) (feed > 5.0)
    setFillStyle c b.Text
    for k in 0 .. 2 do
        let fy = 266.0 + fmod (t * 90.0 + float k * 32.0) 70.0
        circle c (600.0 + float k * 6.0) fy 3.0
        fill c
    setFillStyle c b.Signal
    for k in 0 .. 3 do
        let fy = 272.0 + fmod (t * 100.0 + float k * 33.0) 126.0
        circle c (505.0 + float (k % 2) * 8.0) fy 3.0
        fill c
    // the stockpiles: gravel and grit are what they are, the sand pile grows with the stock
    let sandH = 40.0 + 100.0 * clamp 0.0 1.0 ((values.[4] - 1200.0) / 1800.0)
    let pile (x: float) (w: float) (h: float) (color: string) : unit =
        beginPath c
        moveTo c x 470.0
        lineTo c (x + w / 2.0) (470.0 - h)
        lineTo c (x + w) 470.0
        closePath c
        setFillStyle c color
        fill c
        setStrokeStyle c b.Control
        setLineWidth c 2.0
        stroke c
    pile 860.0 100.0 sandH b.Raised
    pile 790.0 80.0 62.0 b.Surface
    pile 700.0 80.0 52.0 b.Line
    // the settling pond for the slurry, and the pipe that brings it
    setStrokeStyle c b.Muted
    setLineWidth c 3.0
    setLineDash c [ 8.0; 6.0 ]
    setLineDashOffset c (-(t * 40.0 * spray))
    beginPath c
    moveTo c 485.0 276.0
    lineTo c 420.0 380.0
    lineTo c 385.0 430.0
    stroke c
    setLineDash c []
    tank c b t 330.0 428.0 110.0 42.0 (values.[3] / 100.0) b.Muted
    text c b "loader" 70.0 492.0 12 b.Muted "center"
    text c b "hopper" 240.0 492.0 12 b.Muted "center"
    text c b "pond" 385.0 492.0 12 b.Muted "center"
    text c b "screen" 545.0 492.0 12 b.Muted "center"
    text c b "gravel, grit, sand" 840.0 492.0 12 b.Muted "center"
    reading c b 0 150.0 262.0
    reading c b 1 420.0 140.0
    reading c b 2 580.0 140.0
    reading c b 3 450.0 426.0
    reading c b 4 800.0 250.0

/// the banner over the picture when something needs a person
let banner (c: Context2D) (b: Brand) : unit =
    let defs = tagsOf plant
    let mutable worst = Normal
    let mutable attention = 0
    for i in 0 .. defs.Length - 1 do
        if Alarm.needsAttention alarms.[i] then attention <- attention + 1
        if Alarm.severity alarms.[i].Level > Alarm.severity worst then worst <- alarms.[i].Level
    if attention > 0 then
        let color = if Alarm.severity worst >= 2 then b.Danger else b.Warning
        let on = (int (t * 2.0)) % 2 = 0
        box c 20.0 14.0 300.0 34.0 17.0 (if on then color else b.Surface) color
        text c b (string attention + (if attention = 1 then " alarm needs attention" else " alarms need attention")) 170.0 36.0 14 (if on then b.OnPrimary else b.Text) "center"

// ── the page ───────────────────────────────────────────────────────

let pillClass (s: State) : string =
    match s.Level with
    | Normal -> "ok"
    | Low | High -> "warn"
    | LowLow | HighHigh -> "alarm"
    | Fault -> "fault"

let renderTable () : unit =
    let defs = tagsOf plant
    let rows =
        [ for i in 0 .. defs.Length - 1 ->
            let d = defs.[i]
            let s = alarms.[i]
            let state =
                match s.Lifecycle with
                | Clear -> levelText s.Level
                | ActiveUnacknowledged -> levelText s.Level + ", to acknowledge"
                | ActiveAcknowledged -> levelText s.Level + ", acknowledged"
                | ReturnedUnacknowledged -> "back to normal, to acknowledge"
            "<tr><th scope=\"row\">" + d.Name + "</th><td class=\"num\">" + fmt d.Decimals values.[i] + " " + d.Unit + "</td><td><span class=\"pill " + pillClass s + "\">" + state + "</span></td></tr>" ]
    setHtml (Element.ofId "tags") (String.concat "" rows)
    let lines = log |> List.map (fun l -> "<li>" + l + "</li>")
    setHtml (Element.ofId "log") (String.concat "" lines)
    let needing = alarms |> Array.filter Alarm.needsAttention |> Array.length
    setText (Element.ofId "attention") (if needing = 0 then "No alarm needs attention" else string needing + (if needing = 1 then " alarm needs attention" else " alarms need attention"))
    setText (Element.ofId "clock") (plantName plant + " — " + clock t)

let mutable last = 0.0
let mutable sinceTable = 1.0
let mutable sinceBrand = 0.0

let rec frame () : unit =
    let nowMs = highNow ()
    let dt = clamp 0.0 0.1 ((nowMs - last) / 1000.0)
    last <- nowMs
    if not paused then
        tick dt
    sinceTable <- sinceTable + dt
    sinceBrand <- sinceBrand + dt
    if sinceBrand > 1.0 then
        brand <- readBrand ()
        sinceBrand <- 0.0
    let c = getContext (Element.ofId "plant")
    withState c (fun () ->
        translate c 0.0 (-top)
        match plant with
        | Mining -> drawMining c brand
        | Board -> drawBoard c brand
        | Bottling -> drawBottling c brand
        | Sand -> drawSand c brand)
    banner c brand
    if sinceTable > 0.4 then
        renderTable ()
        sinceTable <- 0.0
    requestAnimationFrame frame |> ignore

let choose (p: Plant) (id: string) : unit =
    select p
    for other in [ "mining"; "board"; "bottling"; "sand" ] do
        setAttr (Element.ofId other) "aria-pressed" (if other = id then "true" else "false")
    renderTable ()

let start () : unit =
    onClick (Element.ofId "mining") (fun () -> choose Mining "mining")
    onClick (Element.ofId "board") (fun () -> choose Board "board")
    onClick (Element.ofId "bottling") (fun () -> choose Bottling "bottling")
    onClick (Element.ofId "sand") (fun () -> choose Sand "sand")
    onClick (Element.ofId "acknowledge") (fun () -> acknowledgeAll ())
    onClick (Element.ofId "provoke") (fun () -> faultAt <- t)
    onClick (Element.ofId "pause") (fun () ->
        paused <- not paused
        setText (Element.ofId "pause") (if paused then "Resume" else "Pause")
        setAttr (Element.ofId "pause") "aria-pressed" (if paused then "true" else "false"))
    select Mining
    last <- highNow ()
    renderTable ()
    requestAnimationFrame frame |> ignore
