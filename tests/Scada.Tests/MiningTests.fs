/// The tests of the mining plant: the conservation of the ore, the controller's program and its sequences, the interlocks, the faults and what the alarm system makes of them, and the instruments' own data.  The
/// plant is run for minutes of its own time (a tick is half a second), the same under .NET and as WebAssembly GC.
module FSharp.Wasm.Scada.Tests.MiningTests

open Wasmecto
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining

/// A plant that has been started and has settled: the primed start is steady within minutes, but the slow loops (the SAG power) need half an hour to close in on their set points.
let private settled () : Plant = Plant.running 1800.0

let private balance (f: Field) : float = f.Fed - f.Shipped - f.Tailed - Process.solids f

let private drive (id: string) : int = (Drives.tryIndex id).Value

/// Seconds of plant time until `until` holds, in ticks of half a second, or `limit` if it never does.
let private within (p: Plant) (limit: float) (until: Plant -> bool) : float =
    let t0 = p.Time
    while p.Time - t0 < limit && not (until p) do
        p.Run Process.stepSeconds
    p.Time - t0

let private allRunning (p: Plant) (area: string) : bool =
    let g = Control.groupOfArea area
    p.Group g.Name = GroupState.Running

/// The operator has something to look at: the alarm is active, or it has come and gone without anyone having seen it.
let private attention (p: Plant) (id: string) : bool =
    Alarms.tryFind id p.Alarms |> Option.exists (fun i -> Alarm.needsAttention p.Alarms.States.[i])

let private unacknowledged (p: Plant) (area: string) : int = (Alarms.countArea area p.Alarms).Unacknowledged

let private active (p: Plant) (id: string) : bool =
    Alarms.tryFind id p.Alarms |> Option.exists (fun i -> Alarm.isActive p.Alarms.States.[i])

let private physics =
    testList "Mining.Process" [
        testCase "the ore is conserved over an hour of production" <| fun () ->
            let p = Plant.running 3600.0
            Expect.isLessThan (abs (balance p.Field)) 1e-3 "fed − shipped − tailed − in the plant"
            Expect.isGreaterThan p.Field.Shipped 0.0 "concentrate was shipped"
        testCase "the ore is conserved through every fault, its reset and the restart" <| fun () ->
            for fault in Fault.all do
                let p = settled ()
                p.Do(Inject fault)
                p.Run 600.0
                p.Do ResetTrips
                p.Run 5.0
                p.Do StartPlant
                p.Run 600.0
                Expect.isLessThan (abs (balance p.Field)) 1e-3 (Fault.name fault)
        testCase "a step does not touch the field it is given" <| fun () ->
            let p = settled ()
            let f = p.Field
            let before = { f with Drives = Array.copy f.Drives }
            let a = Process.step Process.stepSeconds p.Inputs f
            let b = Process.step Process.stepSeconds p.Inputs f
            Expect.equal f before "the field is as it was"
            Expect.equal a b "the same field and inputs give the same next field"
        testCase "two plants given the same commands are the same plant" <| fun () ->
            let run () =
                let p = Plant()
                p.Do StartPlant
                p.Run 300.0
                p.Do(Inject PumpFailure)
                p.Run 300.0
                p
            let a = run ()
            let b = run ()
            Expect.equal a.Field b.Field "the field"
            Expect.equal a.Alarms.States b.Alarms.States "the alarms"
            Expect.equal (a.Trend 0) (b.Trend 0) "the history"
        testCase "the plant at rest stays at rest: nothing runs, nothing is shipped" <| fun () ->
            let p = Plant()
            p.Run 600.0
            Expect.equal p.Field.Shipped 0.0 "no concentrate"
            Expect.equal p.Kpi.PowerMw 0.0 "no power"
            Expect.equal p.Kpi.Availability 1.0 "nothing asked, nothing missing"
    ]

let private controller =
    testList "Mining.Controller" [
        testCase "the controller's program is accepted by the soft PLC" <| fun () ->
            let p = Plant()
            Expect.isTrue p.Started "downloaded and running"
            Expect.equal (p.Controller.Resource.Value.TakeFaults().Length) 0 "no runtime fault after the first scans"
        testCase "every drive has its feedback, fault and run signals, and the controller has an output for every valve" <| fun () ->
            for d in Drives.all do
                let n = Drives.stName d
                for s in [ n + "_fb"; n + "_flt"; n + "_run"; n + "_man"; n + "_start"; n + "_stop" ] do
                    Expect.isTrue (Control.signals |> List.exists (fun x -> x.Name = s)) (d.Id + " has " + s)
            for s in [ "v_mill_water"; "v_sump_water"; "v_rough"; "v_clean"; "v_makeup" ] do
                Expect.isTrue (Control.signals |> List.exists (fun x -> x.Name = s)) s
        testCase "signal addresses are unique" <| fun () ->
            let addresses = Control.signals |> List.map (fun s -> s.Address)
            Expect.equal (List.distinct addresses |> List.length) addresses.Length "no two signals share an address"
        testCase "the crusher line starts from the belt back to the feeder" <| fun () ->
            let p = Plant()
            let first = Array.create Drives.count nan
            p.Do(StartGroup "crush")
            for _ in 1 .. 240 do
                p.Run Process.stepSeconds
                for i in 0 .. Drives.count - 1 do
                    if p.Field.Drives.[i].Cmd && System.Double.IsNaN first.[i] then first.[i] <- p.Time
            let t (id: string) = first.[drive id]
            Expect.isFalse (System.Double.IsNaN (t "AF-101")) "the feeder was started"
            Expect.isTrue (t "CV-101" < t "CR-101") "the belt before the crusher"
            Expect.isTrue (t "CR-101" < t "AF-101") "the crusher before the feeder"
            Expect.isTrue (allRunning p Areas.Crushing) "and the line runs"
        testCase "a drive is not started by hand while what it needs is not running" <| fun () ->
            let p = Plant()
            let af = drive "AF-101"
            p.Do(DriveManual(af, true))
            p.Do(StartDrive af)
            p.Run 10.0
            Expect.isFalse p.Field.Drives.[af].Cmd "the crusher is not running: the feeder's interlock holds"
            Expect.isFalse (p.Permitted af) "and the interlock says so"
        testCase "the emergency stop stops every drive within a scan and holds until it is released" <| fun () ->
            let p = settled ()
            Expect.isTrue (p.Field.Drives |> Array.exists (fun d -> d.Cmd)) "running before"
            p.Do(EmergencyStop true)
            p.Run 2.0
            Expect.isTrue (p.EmergencyStopped) "pressed"
            Expect.isFalse (p.Field.Drives |> Array.exists (fun d -> d.Cmd)) "nothing is commanded"
            p.Do StartPlant
            p.Run 30.0
            Expect.isFalse (p.Field.Drives |> Array.exists (fun d -> d.Cmd)) "a start does nothing while it is pressed"
            p.Do(EmergencyStop false)
            p.Do StartPlant
            p.Run 120.0
            Expect.isTrue (allRunning p Areas.Crushing) "released and started: it runs again"
        testCase "stopping a group stops it from the front: the feeder first, the belt last" <| fun () ->
            let p = settled ()
            let last = Array.create Drives.count nan
            p.Do(StopGroup "crush")
            for _ in 1 .. 240 do
                p.Run Process.stepSeconds
                for i in 0 .. Drives.count - 1 do
                    if not p.Field.Drives.[i].Cmd && System.Double.IsNaN last.[i] then last.[i] <- p.Time
            let t (id: string) = last.[drive id]
            Expect.isFalse (System.Double.IsNaN (t "CV-101")) "the belt was stopped"
            Expect.isTrue (t "AF-101" <= t "CR-101") "the feeder before the crusher"
            Expect.isTrue (t "CR-101" <= t "CV-101") "the crusher before the belt"
        testCase "a loop in manual keeps the output the operator gave" <| fun () ->
            let p = settled ()
            p.Do(LoopAuto("af", false))
            p.Do(LoopOutput("af", 0.40))
            p.Run 20.0
            Expect.isFalse (p.LoopAuto "af") "manual"
            Expect.isTrue (abs (p.LoopOutput "af" - 0.40) < 1e-6) "the output is what was given"
        testCase "a loop in auto follows its set point: a lower power set point takes the reclaim feeder down and the mill's power with it" <| fun () ->
            let p = settled ()
            let y0 = p.LoopOutput "rf"
            let kw0 = Process.sagKw p.Field
            p.Do(LoopSetPoint("rf", 5000.0))
            p.Run 300.0
            Expect.isLessThan (p.LoopOutput "rf") (y0 - 0.2) "the controller took the feeder down"
            Expect.isLessThan (Process.sagKw p.Field) (kw0 - 500.0) "and the power followed"
    ]

let private faults =
    testList "Mining.Faults" [
        testCase "a crusher jam trips the crusher and the crushing group, and only crushing is told" <| fun () ->
            let p = settled ()
            p.Do(Inject CrusherJam)
            let t = within p 120.0 (fun p -> p.Status (drive "CR-101") = Faulted)
            Expect.isTrue (t < 120.0) "the crusher trips"
            p.Run 2.0
            Expect.equal (p.Group "crush") Tripped "the controller has seen it: the group says so"
            Expect.isTrue (active p "CR-101.TRIP") "the alarm of the protection"
            Expect.isGreaterThan (unacknowledged p Areas.Crushing) 0 "crushing has something to look at"
            for area in [ Areas.Flotation; Areas.Thickening; Areas.Utilities ] do
                Expect.equal (unacknowledged p area) 0 (area + " is not told")
        testCase "reset and start recover the line" <| fun () ->
            let p = settled ()
            p.Do(Inject CrusherJam)
            p.Run (Fault.duration CrusherJam + 30.0)
            p.Do ResetTrips
            p.Run 5.0
            p.Do(StartGroup "crush")
            let t = within p 300.0 (fun p -> allRunning p Areas.Crushing)
            Expect.isTrue (t < 300.0) "the crushing group runs again"
            p.Run 60.0
            Expect.equal (p.Status (drive "CR-101")) On "the crusher is up to speed"
        testCase "a tripped drive stays tripped until it is reset, and a reset does not help while the fault is there" <| fun () ->
            let p = settled ()
            p.Do(Inject PumpFailure)
            p.Run 60.0
            let a = drive "PU-201A"
            Expect.equal (p.Status a) Faulted "the pump is faulted"
            p.Do ResetTrips
            p.Run 5.0
            Expect.equal (p.Status a) Faulted "it is still there: the pump stays faulted"
        testCase "the second pump takes over when the first fails, and the mill goes on" <| fun () ->
            let p = settled ()
            p.Do(Inject PumpFailure)
            p.Run 120.0
            Expect.equal (p.Status (drive "PU-201A")) Faulted "A has failed"
            Expect.equal (p.Status (drive "PU-201B")) On "B is on"
            Expect.equal (p.Group "mill") GroupState.Running "the mill group has not tripped"
            Expect.isGreaterThan p.Kpi.Throughput 200.0 "ore still goes through"
        testCase "a blocked cyclone raises the pressure and the alarm of it" <| fun () ->
            let p = settled ()
            let before = Process.cycloneKpa p.Field
            p.Do(Inject CycloneBlock)
            p.Run 120.0
            Expect.isGreaterThan (Process.cycloneKpa p.Field) (before + 30.0) "the feed pressure rises"
            Expect.isTrue (attention p "PIT-201") "and it alarmed: the operator has to look at it"
        testCase "a water loss ends in the mill group stopping and the level alarm" <| fun () ->
            let p = settled ()
            p.Do(Inject WaterLoss)
            let t = within p 3600.0 (fun p -> p.Group "mill" <> GroupState.Running)
            Expect.isTrue (t < 3600.0) "the mill stops when the tank runs low"
            Expect.isTrue (active p "LIT-501") "the water tank alarms"
        testCase "no fault pushes the mills beyond their protection" <| fun () ->
            for fault in Fault.all do
                let p = settled ()
                p.Do(Inject fault)
                let mutable worst = 0.0
                for _ in 1 .. 600 do
                    p.Run 2.0
                    worst <- max worst (Process.sagLoad p.Field)
                Expect.isLessThan worst 112.0 (Fault.name fault + ": the SAG load stays below what the protection allows")
        testCase "an alarm that is acknowledged and gone is clear" <| fun () ->
            let p = settled ()
            p.Do(Inject CrusherJam)
            p.Run 120.0
            p.Do ResetTrips
            p.Run 400.0
            p.Do AcknowledgeAll
            p.Run 10.0
            Expect.isFalse (active p "CR-101.TRIP") "returned and acknowledged"
        testCase "acknowledging an area acknowledges its alarms and no others" <| fun () ->
            let p = settled ()
            p.Do(Inject CrusherJam)
            p.Do(Inject BlowerTrip)
            p.Run 90.0
            let flotation = unacknowledged p Areas.Flotation
            p.Do(AcknowledgeArea Areas.Crushing)
            Expect.equal (unacknowledged p Areas.Crushing) 0 "crushing is acknowledged"
            Expect.equal (unacknowledged p Areas.Flotation) flotation "flotation is as it was"
    ]

let private instruments =
    testList "Mining.Instruments" [
        testCase "tag ids are unique, areas are the plant's, ranges are ordered" <| fun () ->
            let ids = Points.all |> Array.map (fun p -> p.Tag.Id)
            Expect.equal (Array.distinct ids |> Array.length) ids.Length "unique tag ids"
            for p in Points.all do
                Expect.isTrue (List.contains p.Tag.Area Areas.all) (p.Tag.Id + " is in an area of the plant")
                Expect.isLessThan (fst p.Tag.Range) (snd p.Tag.Range) (p.Tag.Id + " has a range")
        testCase "every drive has its trip point, in its area" <| fun () ->
            let p0 = Plant()
            for d in Drives.all do
                match Alarms.tryFind (d.Id + ".TRIP") p0.Alarms with
                | Some i -> Expect.equal p0.Alarms.Tags.[i].Area d.Area (d.Id + " trip is in its area")
                | None -> Expect.isTrue false (d.Id + " has no trip point")
        testCase "the value that a point out of service feeds the alarms is inside its limits, beyond the deadband: it never alarms by itself" <| fun () ->
            for p in Points.all do
                let v = Points.neutral p
                let l = p.Tag.Limits
                let (lo, hi) = p.Tag.Range
                Expect.isTrue (v > lo && v < hi) (p.Tag.Id + " is in its range")
                for h in [ l.High; l.HighHigh ] |> List.choose id do
                    Expect.isLessThan v (h - l.Deadband) (p.Tag.Id + " is below a high limit")
                for x in [ l.Low; l.LowLow ] |> List.choose id do
                    Expect.isGreaterThan v (x + l.Deadband) (p.Tag.Id + " is above a low limit")
        testCase "a plant that is running alarms nothing new once it has settled" <| fun () ->
            let p = settled ()
            let before = (Alarms.countAll p.Alarms).Active
            p.Run 1200.0
            Expect.equal (Alarms.countAll p.Alarms).Active before "no alarm appeared by itself"
            Expect.equal (Alarms.countAll p.Alarms).Active 0 "and nothing is active at all"
        testCase "the history holds one sample every five seconds, at most a ring of them, and ends with the present" <| fun () ->
            let p = Plant()
            p.Do StartPlant
            p.Run 600.0
            Expect.equal (p.Trend 0).Length 120 "ten minutes at five seconds"
            Expect.equal p.SampleSeconds 5.0 "the interval"
            p.Run 4200.0
            Expect.equal (p.Trend 0).Length 720 "a ring"
            let last (k: int) = Array.last (p.Trend k)
            for k in 0 .. Points.analog.Length - 1 do
                Expect.equal (last k) (float32 (Points.analog.[k].Read p.Field)) (Points.analog.[k].Tag.Id + " ends with the present")
        testCase "the figures of a working plant are the figures of a concentrator" <| fun () ->
            let p = settled ()
            p.Run 1200.0
            let k = p.Kpi
            Expect.isTrue (k.Throughput > 500.0 && k.Throughput < 800.0) (sprintf "throughput %.0f t/h" k.Throughput)
            Expect.isTrue (k.Recovery > 80.0 && k.Recovery < 93.0) (sprintf "recovery %.1f %%" k.Recovery)
            Expect.isTrue (k.PowerMw > 8.0 && k.PowerMw < 20.0) (sprintf "power %.1f MW" k.PowerMw)
            Expect.isTrue (k.KwhPerT > 10.0 && k.KwhPerT < 30.0) (sprintf "energy %.1f kWh/t" k.KwhPerT)
            Expect.isTrue (k.Availability > 0.99) "everything that is asked to run runs"
        testCase "the speed of the simulation is the plant's seconds per second of the screen" <| fun () ->
            let p = Plant()
            p.Speed <- 10.0
            p.Advance 1.0
            Expect.isTrue (abs (p.Time - 10.0) < 0.5) "ten seconds of plant time in one of the screen's"
            p.Advance 3600.0
            Expect.isLessThan p.Time 60.0 "a tab that was in the background does not owe the plant an hour"
    ]

let suites = [ physics; controller; faults; instruments ]
