namespace FSharp.Wasm.Scada.Mining

open System.Collections.Generic
open FSharp.Wasm.Telemetry

// the controller's own names (`Field`, `Tag`) are also names of ours: its types are written out where they are used
type private Value = FSharp.Wasm.Plc.Value

/// What an operator can do at the control room: press the buttons of a group or of a drive, change a loop, acknowledge an alarm, press the emergency stop, and (in the simulator) put a fault into the field.
type Command =
    | StartPlant
    | StopPlant
    | StartGroup of string
    | StopGroup of string
    | StartDrive of int
    | StopDrive of int
    | DriveManual of int * bool
    | LoopAuto of string * bool
    | LoopSetPoint of string * float
    | LoopOutput of string * float
    | EmergencyStop of bool
    | ResetTrips
    | Collector of float
    | Flocculant of float
    | AirFlow of float
    | MillWaterRatio of float
    | Acknowledge of int
    | AcknowledgeArea of string
    | AcknowledgeAll
    | Shelve of int
    | Unshelve of int
    | Inject of Fault
    | Clear of Fault

/// What a group of drives is doing: the state a start button and a state chip show.
type GroupState =
    | Stopped
    /// The operator asked for a start and a permissive is missing.
    | Waiting
    | Starting
    | Running
    | Stopping
    | Tripped

/// What a drive is doing, from what the field says.
type DriveStatus =
    | Off
    | Starting
    | On
    | Coasting
    | Faulted

/// The figures a shift looks at first.
type Kpi =
    { /// Ore into the SAG mill, t/h.
      Throughput: float
      /// Concentrate, t/h.
      Concentrate: float
      /// Per cent of the copper.
      Recovery: float
      /// Plant power, MW.
      PowerMw: float
      /// Ore milled since the start, kt.
      MilledKt: float
      /// Concentrate shipped since the start, t.
      ShippedT: float
      /// kWh per t of ore milled in the last minutes (not the whole run: the plant was at rest for a while).
      KwhPerT: float
      /// How many of the drives that are asked to run do run.
      Availability: float }

/// The plant with its controller: the field, the soft PLC that runs the Structured Text of `Control`, the alarm system and the history.  A tick is half a second of the plant's time: the field reports to the
/// controller, the controller scans, the field gets what the controller says, and the alarms look at the new readings.  It is a class because the soft PLC is one; everything it holds that can be compared is a value.
type Plant() =
    let plc = FSharp.Wasm.Plc.SoftPlc()

    let started =
        match plc.Download(Control.program, 0L) with
        | Ok() ->
            plc.Run 0L
            true
        | Error problems -> failwith ("the controller's program has mistakes: " + (problems |> List.truncate 3 |> List.map (fun p -> p.Message) |> String.concat "; "))

    /// The values the operator gives, by signal: what stays (set points, modes) and what is pressed for one scan.
    let operator = Dictionary<string, Value>()
    let pressed = List<string>()

    let mutable field : Field = Process.fedAtStart { Process.initial with Header = 0.0 }
    let mutable alarms : Alarms = Alarms.create Points.tags
    let mutable inputs : Inputs = Process.idle
    let mutable owed = 0.0
    let mutable speed = 20.0
    let mutable energy : (float * float) list = []

    // the history of the instruments: a ring of the last `ringLength` samples of each, one every `sampleEvery` ticks
    let ringLength = 720
    let sampleEvery = 10
    let ring : float32[][] = Array.init Points.analog.Length (fun _ -> Array.zeroCreate ringLength)
    let mutable ringCount = 0
    let mutable ticks = 0

    let setBool (name: string) (b: bool) : unit = operator.[name] <- Value.VBool b
    let setReal (name: string) (x: float) : unit = operator.[name] <- Value.VReal x

    do
        for s in Control.operatorInputs do
            operator.[s.Name] <- if s.Type = "BOOL" then Value.VBool false else Value.VReal 0.0
        setBool "estop_ok" true
        for l in Control.loops do
            setBool (l.Name + "_auto") true
            setReal (l.Name + "_sp") l.Sp
            setReal (l.Name + "_yman") l.Start
        setReal "sp_collector" 25.0
        setReal "sp_flocc" 20.0
        setReal "sp_air" 55.0
        setReal "sp_mw_ratio" 0.35

    let resource () = plc.Resource.Value

    let bit (name: string) : bool =
        match resource().Output (Control.find name).Address with
        | Some(Value.VBool b) -> b
        | _ -> false

    let num (name: string) : float =
        match resource().Output (Control.find name).Address with
        | Some(Value.VReal x) -> x
        | Some(Value.VInt i) -> float i
        | _ -> 0.0

    let write (address: string) (v: Value) : unit = resource().SetInput(address, v) |> ignore

    /// One tick of half a second.
    let tick () : unit =
        let f = field
        // the field reports
        for i in 0 .. Drives.count - 1 do
            let n = Drives.stName Drives.all.[i]
            write (Control.find (n + "_fb")).Address (Value.VBool(f.Drives.[i].Cmd && not f.Drives.[i].Tripped))
            write (Control.find (n + "_flt")).Address (Value.VBool f.Drives.[i].Tripped)
        for k in 0 .. Points.analog.Length - 1 do
            let p = Points.analog.[k]
            write (Control.find (Points.stName p.Tag.Id)).Address (Value.VReal(p.Read f))
        // the operator gives
        for s in Control.operatorInputs do
            write s.Address operator.[s.Name]
        // the controller scans
        plc.Tick(int64 (System.Math.Round(f.Time * 1000.0)) + 500L)
        for name in pressed do
            operator.[name] <- Value.VBool false
        pressed.Clear()
        // the field gets
        let run = Array.init Drives.count (fun i -> bit (Drives.stName Drives.all.[i] + "_run"))
        let reference = Array.init Drives.count (fun i -> if Drives.all.[i].Variable then num (Drives.stName Drives.all.[i] + "_ref") else 1.0)
        inputs <-
            { Run = run
              Ref = reference
              MillWater = num "v_mill_water"
              SumpWater = num "v_sump_water"
              RoughValve = num "v_rough"
              CleanValve = num "v_clean"
              Makeup = num "v_makeup"
              Collector = num "o_collector"
              Flocculant = num "o_flocc"
              AirLoad = bit "air_load"
              Reset = bit "reset_out" }
        field <- Process.step Process.stepSeconds inputs f
        // the alarms look
        let g = field
        let values = Array.init Points.all.Length (fun k -> let p = Points.all.[k] in if p.Enabled g then p.Read g else Points.neutral p)
        alarms <- Alarms.step g.Time values [||] alarms
        // the history
        ticks <- ticks + 1
        if ticks % sampleEvery = 0 then
            let slot = ringCount % ringLength
            for k in 0 .. Points.analog.Length - 1 do
                ring.[k].[slot] <- float32 (Points.analog.[k].Read g)
            ringCount <- ringCount + 1
        energy <- (g.Time, g.Kwh) :: (energy |> List.filter (fun (t, _) -> g.Time - t < 600.0))

    member _.Field : Field = field
    member _.Alarms : Alarms = alarms
    member _.Time : float = field.Time
    member _.Inputs : Inputs = inputs
    member _.Controller : FSharp.Wasm.Plc.SoftPlc = plc
    member _.Started : bool = started

    /// How many seconds of the plant's time pass in a second of the screen's.
    member _.Speed
        with get () : float = speed
        and set (v: float) = speed <- v

    /// A second of the plant is half a tick: advance by what the screen's clock gave, never more than `limit` ticks at once (a tab that was in the background does not owe the plant an hour).
    member _.Advance(wallSeconds: float) : unit =
        owed <- owed + wallSeconds * speed
        let mutable n = 0
        while owed >= Process.stepSeconds && n < 60 do
            tick ()
            owed <- owed - Process.stepSeconds
            n <- n + 1
        if n = 60 then owed <- 0.0

    /// `seconds` of the plant's time, as fast as it can be run (the tests, and the start of a demo that opens with the plant running).
    member _.Run(seconds: float) : unit =
        for _ in 1 .. int (seconds / Process.stepSeconds) do
            tick ()

    member _.Do(c: Command) : unit =
        let press (name: string) =
            operator.[name] <- Value.VBool true
            pressed.Add name
        let name (i: int) = Drives.stName Drives.all.[i]
        match c with
        | StartPlant -> for g in Control.groups do press ("cmd_" + g.Name + "_start")
        | StopPlant -> for g in Control.groups do press ("cmd_" + g.Name + "_stop")
        | StartGroup g -> press ("cmd_" + g + "_start")
        | StopGroup g -> press ("cmd_" + g + "_stop")
        | StartDrive i -> press (name i + "_start")
        | StopDrive i -> press (name i + "_stop")
        | DriveManual(i, on) -> setBool (name i + "_man") on
        | LoopAuto(l, on) -> setBool (l + "_auto") on
        | LoopSetPoint(l, v) -> setReal (l + "_sp") v
        | LoopOutput(l, v) -> setReal (l + "_yman") v
        | EmergencyStop pressedIn -> setBool "estop_ok" (not pressedIn)
        | ResetTrips -> press "trip_reset"
        | Collector v -> setReal "sp_collector" v
        | Flocculant v -> setReal "sp_flocc" v
        | AirFlow v -> setReal "sp_air" v
        | MillWaterRatio v -> setReal "sp_mw_ratio" v
        | Acknowledge i -> alarms <- Alarms.acknowledge field.Time Points.all.[i].Tag.Id alarms
        | AcknowledgeArea area -> alarms <- Alarms.acknowledgeWhere field.Time (fun t -> t.Area = area) alarms
        | AcknowledgeAll -> alarms <- Alarms.acknowledgeAll field.Time alarms
        | Shelve i -> alarms <- Alarms.shelve Points.all.[i].Tag.Id alarms
        | Unshelve i -> alarms <- Alarms.unshelve Points.all.[i].Tag.Id alarms
        | Inject fault -> field <- Process.inject fault field
        | Clear fault -> field <- Process.clear fault field

    // ── what the screens read ──

    member _.EmergencyStopped : bool = (match operator.["estop_ok"] with Value.VBool b -> not b | _ -> false)

    member _.Manual(i: int) : bool = (match operator.[Drives.stName Drives.all.[i] + "_man"] with Value.VBool b -> b | _ -> false)

    /// The interlock of a drive lets it run.
    member _.Permitted(i: int) : bool = bit (Drives.stName Drives.all.[i] + "_ok")

    member _.Status(i: int) : DriveStatus =
        let d = field.Drives.[i]
        if d.Tripped then Faulted
        elif d.Cmd then (if d.Speed >= 0.95 * (if Drives.all.[i].Variable then d.Ref else 1.0) then On else Starting)
        elif d.Speed > 0.02 then Coasting
        else Off

    member _.Group(name: string) : GroupState =
        let g = Control.group name
        let level = int (num (name + "_level"))
        let go = bit (name + "_go")
        let count = g.Stages.Length
        if bit (name + "_fault") then Tripped
        elif go && level = count && g.Stages |> List.forall (fun s -> s |> List.exists (fun i -> field.Drives.[i].Cmd)) then Running
        elif go && level = 0 then Waiting
        elif go then GroupState.Starting
        elif level > 0 then Stopping
        else GroupState.Stopped

    member _.LoopOutput(name: string) : float = num (name + "_y")

    member _.LoopSetPoint(name: string) : float = (match operator.[name + "_sp"] with Value.VReal v -> v | _ -> 0.0)

    member _.LoopAuto(name: string) : bool = (match operator.[name + "_auto"] with Value.VBool b -> b | _ -> false)

    /// An operator set point that belongs to no loop: the dosing of the reagents, the air and the mill water ratio (`collector`, `flocc`, `air`, `mw_ratio`).
    member _.Dose(name: string) : float = (match operator.["sp_" + name] with Value.VReal v -> v | _ -> 0.0)

    member _.SagOverload : bool = bit "sag_over"

    /// The last values of an instrument, the oldest first: up to `ringLength` samples, one every `sampleEvery` ticks (five seconds of the plant's time).
    member _.Trend(index: int) : float32[] =
        let n = min ringCount ringLength
        let first = if ringCount > ringLength then ringCount % ringLength else 0
        Array.init n (fun k -> ring.[index].[(first + k) % ringLength])

    member _.SampleSeconds : float = float sampleEvery * Process.stepSeconds

    member _.Kpi : Kpi =
        let f = field
        let throughput = Process.belt2Rate f
        let wanted = f.Drives |> Array.filter (fun d -> d.Cmd) |> Array.length
        let running = f.Drives |> Array.filter (fun d -> d.Cmd && not d.Tripped) |> Array.length
        let kwh =
            match List.tryLast energy with
            | Some(t0, e0) when f.Time - t0 > 30.0 && throughput > 50.0 -> (f.Kwh - e0) / max 1.0 (Process.belt2Rate f * (f.Time - t0) / 3600.0)
            | _ -> 0.0
        { Throughput = throughput
          Concentrate = Process.concentrateRate f
          Recovery = 100.0 * Process.recovery f
          PowerMw = Process.totalKw f / 1000.0
          MilledKt = f.Milled / 1000.0
          ShippedT = f.Shipped
          KwhPerT = kwh
          Availability = if wanted = 0 then 1.0 else float running / float wanted }

module Plant =
    /// The plant at the start of a shift's demonstration: every group started and run for `seconds`, so that the screen opens on a plant that is working.
    let running (seconds: float) : Plant =
        let p = Plant()
        p.Do StartPlant
        p.Run seconds
        // the alarms of the start-up are the previous shift's: they have been looked at
        p.Do AcknowledgeAll
        p
