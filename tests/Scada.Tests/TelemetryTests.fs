/// The tests of FSharp.Wasm.Telemetry: the level of a value against limits with a deadband, the life of an alarm (raised, acknowledged, returned, cleared, escalated, eased), the delay, a bad
/// reading, shelving, a value that shivers on its limit, and the compression of a history.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Scada.Tests.TelemetryTests

open Wasmecto
open FSharp.Wasm.Telemetry

let private at (t: float) (v: float) : Sample = { Time = t; Value = v; Quality = Good }
let private kinds (es: Event list) : string = es |> List.map (fun e -> string e.Kind) |> String.concat ","
let private limits : Limits = { Limits.none with High = Some 80.0; HighHigh = Some 90.0; Low = Some 20.0; LowLow = Some 10.0; Deadband = 2.0 }

/// A run of readings through the alarm, one at a time: the state and the events of each.
let private feed (l: Limits) (readings: Sample list) : State * Event list =
    let mutable s = Alarm.initial
    let mutable all = []
    for r in readings do
        let (s', es) = Alarm.step l s r
        s <- s'
        all <- all @ es
    (s, all)

let level =
    testList "Telemetry.Level" [
        testCase "a limit is entered at the limit and left when the value is back by the deadband" <| fun () ->
            let l = { Limits.none with High = Some 80.0; Deadband = 5.0 }
            let at' (current: Level) (v: float) = Alarm.level l current v
            Expect.equal (at' Normal 79.9) Normal "below"
            Expect.equal (at' Normal 80.0) High "at the limit"
            Expect.equal (at' High 76.0) High "back, but not by the deadband"
            Expect.equal (at' High 74.9) Normal "back by the deadband"
        testCase "the second limit is more than the first, and a value that comes down passes through the first" <| fun () ->
            let at' (current: Level) (v: float) = Alarm.level limits current v
            Expect.equal (at' Normal 85.0) High "the first"
            Expect.equal (at' High 91.0) HighHigh "the second"
            Expect.equal (at' HighHigh 89.0) HighHigh "held by the deadband"
            Expect.equal (at' HighHigh 87.0) High "down to the first"
            Expect.equal (at' High 70.0) Normal "and out"
            Expect.equal (at' Normal 15.0) Low "the low side"
            Expect.equal (at' Low 5.0) LowLow "the second low"
            Expect.equal (at' LowLow 11.0) LowLow "held"
            Expect.equal (at' LowLow 13.0) Low "down to the first low"
        testCase "a limit that is not set is not watched" <| fun () ->
            Expect.equal (Alarm.level Limits.none Normal 1.0e9) Normal "nothing alarms"
            Expect.equal (Alarm.level { Limits.none with High = Some 5.0 } Normal -1.0e9) Normal "a high limit does not watch the low side"
    ]

let alarm =
    testList "Telemetry.Alarm" [
        testCase "the life of an alarm: raised, acknowledged, cleared" <| fun () ->
            let (s, es) = feed limits [ at 0.0 50.0; at 1.0 85.0 ]
            Expect.equal (s.Level, s.Lifecycle) (High, ActiveUnacknowledged) "raised"
            Expect.equal (kinds es) "Raised" "told once"
            Expect.isTrue (Alarm.needsAttention s) "a person is needed"
            let (s2, es2) = Alarm.acknowledge 2.0 s
            Expect.equal s2.Lifecycle ActiveAcknowledged "acknowledged"
            Expect.equal (kinds es2) "Acknowledged" "told"
            Expect.isFalse (Alarm.needsAttention s2) "nobody needed"
            let (s3, es3) = Alarm.step limits s2 (at 3.0 50.0)
            Expect.equal (s3.Level, s3.Lifecycle) (Normal, Clear) "the value is back: over"
            Expect.equal (kinds es3) "Cleared" "told"
        testCase "a value that came back before anyone saw it waits for a person" <| fun () ->
            let (s, es) = feed limits [ at 0.0 85.0; at 1.0 50.0 ]
            Expect.equal s.Lifecycle ReturnedUnacknowledged "returned, not acknowledged"
            Expect.equal (kinds es) "Raised,Returned" "told both"
            Expect.isTrue (Alarm.needsAttention s) "still needs a person"
            let (s2, _) = Alarm.acknowledge 2.0 s
            Expect.equal s2.Lifecycle Clear "now it is over"
        testCase "a more severe level has to be acknowledged again, a less severe one does not" <| fun () ->
            let (s, _) = feed limits [ at 0.0 85.0 ]
            let (acked, _) = Alarm.acknowledge 1.0 s
            let (s2, es2) = Alarm.step limits acked (at 2.0 95.0)
            Expect.equal (s2.Level, s2.Lifecycle) (HighHigh, ActiveUnacknowledged) "escalated: unacknowledged again"
            Expect.equal (kinds es2) "Escalated" "told"
            let (acked2, _) = Alarm.acknowledge 3.0 s2
            let (s3, es3) = Alarm.step limits acked2 (at 4.0 85.0)
            Expect.equal (s3.Level, s3.Lifecycle) (High, ActiveAcknowledged) "eased: still acknowledged"
            Expect.equal (kinds es3) "Eased" "told"
        testCase "a value that shivers on its limit raises one alarm with a deadband, and many without" <| fun () ->
            let wobble = [ for i in 0 .. 99 -> at (float i) (if i % 2 = 0 then 80.5 else 79.5) ]
            let (_, withBand) = feed limits wobble
            Expect.equal (kinds withBand) "Raised" "one alarm"
            let (_, without) = feed { limits with Deadband = 0.0 } wobble
            Expect.isTrue (without.Length > 50) "a hundred readings, an alarm for each swing"
        testCase "the delay: the value must stay beyond the limit, and a dip starts it again" <| fun () ->
            let delayed = { limits with Delay = 5.0 }
            let (s, es) = feed delayed [ at 0.0 85.0; at 3.0 86.0 ]
            Expect.equal (s.Level, es.Length) (Normal, 0) "not yet"
            Expect.isTrue s.Pending.IsSome "waiting"
            let (s2, es2) = feed delayed [ at 0.0 85.0; at 2.0 50.0; at 3.0 85.0; at 7.0 85.0 ]
            Expect.equal (s2.Level, es2.Length) (Normal, 0) "the dip started it again: only 4 seconds"
            let (s3, es3) = feed delayed [ at 0.0 85.0; at 3.0 86.0; at 5.0 84.0 ]
            Expect.equal (s3.Level, kinds es3) (High, "Raised") "five seconds beyond the limit"
        testCase "a bad reading is a fault at once, and the value counts again when it is good" <| fun () ->
            let bad = { Time = 1.0; Value = 0.0; Quality = Bad }
            let (s, es) = feed { limits with Delay = 5.0 } [ at 0.0 50.0; bad ]
            Expect.equal (s.Level, kinds es) (Fault, "Raised") "a fault, with no delay"
            let (s2, es2) = Alarm.step limits s (at 2.0 50.0)
            Expect.equal (s2.Level, s2.Lifecycle) (Normal, ReturnedUnacknowledged) "the instrument is back"
            Expect.equal (kinds es2) "Returned" "told"
        testCase "a shelved alarm tells nobody and keeps its state" <| fun () ->
            let shelved = Alarm.shelve Alarm.initial
            let (s, es) = Alarm.step limits shelved (at 0.0 95.0)
            Expect.equal (s.Level, s.Lifecycle, es.Length) (HighHigh, ActiveUnacknowledged, 0) "active, and silent"
            let (s2, es2) = Alarm.step limits (Alarm.unshelve s) (at 1.0 50.0)
            Expect.equal (kinds es2) "Returned" "told again once it is not shelved"
            Expect.equal s2.Lifecycle ReturnedUnacknowledged "and the state was kept"
        testCase "a run of readings gives the end state and every event in order" <| fun () ->
            let (s, es) = Alarm.run limits [| at 0.0 50.0; at 1.0 85.0; at 2.0 95.0; at 3.0 85.0; at 4.0 50.0 |]
            Expect.equal (kinds es) "Raised,Escalated,Eased,Returned" "in order"
            Expect.equal s.Lifecycle ReturnedUnacknowledged "at the end"
            Expect.equal (es |> List.map (fun e -> e.Time)) [ 1.0; 2.0; 3.0; 4.0 ] "when"
    ]

let historian =
    testList "Telemetry.Historian" [
        testCase "a flat line is kept as its ends, a spike is kept, and a heartbeat shows it is alive" <| fun () ->
            let flat = [| for i in 0 .. 99 -> at (float i) 10.0 |]
            let ends = Historian.deadband 0.5 0.0 flat
            Expect.equal ends.Length 2 "the first and the last"
            let spike = Array.copy flat
            spike.[50] <- at 50.0 30.0
            let kept = Historian.deadband 0.5 0.0 spike
            Expect.equal (kept |> Array.map (fun s -> s.Value)) [| 10.0; 30.0; 10.0; 10.0 |] "the spike and the reading after it that came back"
            let beat = Historian.deadband 0.5 25.0 flat
            Expect.equal (beat |> Array.map (fun s -> s.Time)) [| 0.0; 25.0; 50.0; 75.0; 99.0 |] "one every 25 seconds, and the last"
        testCase "a ramp is kept at each step of the deadband, and a change of quality is always kept" <| fun () ->
            let ramp = [| for i in 0 .. 20 -> at (float i) (float i) |]
            let steps = Historian.deadband 4.5 0.0 ramp
            Expect.equal (steps |> Array.map (fun s -> s.Value)) [| 0.0; 5.0; 10.0; 15.0; 20.0 |] "a reading at each step, and the last"
            let q = [| at 0.0 1.0; at 1.0 1.0; { Time = 2.0; Value = 1.0; Quality = Uncertain }; at 3.0 1.0; at 4.0 1.0 |]
            Expect.equal (Historian.deadband 1.0 0.0 q |> Array.map (fun s -> s.Time)) [| 0.0; 2.0; 3.0; 4.0 |] "both changes of quality"
    ]

// ---- the alarm system of a plant --------------------------------------------------------------------------------------------------------------------------------------------------

let private plant : Tag[] =
    let hi (h: float) (hh: float) = Tag.limits None None (Some h) (Some hh) 0.0 0.0
    [| Tag.make "PI-101" "Lube pressure" "Crushing" "kPa" 0 (0.0, 400.0) (Tag.limits (Some 50.0) (Some 100.0) None None 0.0 0.0) Priority.High
       Tag.make "TI-301" "Bearing temperature" "Milling" "C" 1 (0.0, 120.0) (hi 80.0 90.0) Priority.Critical
       Tag.make "LI-302" "Sump level" "Milling" "%" 0 (0.0, 100.0) (hi 85.0 95.0) Priority.Medium
       Tag.make "FI-501" "Flow" "Thickening" "m3/h" 0 (0.0, 900.0) (hi 700.0 800.0) Priority.Low
       Tag.reading "JI-301" "Mill power" "Milling" "kW" 0 (0.0, 12000.0) |]

/// The readings of every tag at `time`; what is not named is normal.
let private readings (overrides: (string * float) list) : float[] =
    plant |> Array.map (fun t ->
        match overrides |> List.tryFind (fun (id, _) -> id = t.Id) with
        | Some (_, v) -> v
        | None -> (match t.Id with "PI-101" -> 250.0 | "TI-301" -> 60.0 | "LI-302" -> 50.0 | "FI-501" -> 400.0 | _ -> 8000.0))

let private run (steps: (float * (string * float) list) list) : Alarms =
    steps |> List.fold (fun a (time, o) -> Alarms.step time (readings o) [||] a) (Alarms.create plant)

let private ids (a: Alarms) (xs: int list) : string list = xs |> List.map (fun i -> a.Tags.[i].Id)

let alarms =
    testList "Telemetry.Alarms" [
        testCase "a plant at rest has no alarm, and nothing is in the journal" <| fun () ->
            let a = run [ (1.0, []); (2.0, []) ]
            Expect.equal (Alarms.summary a) [] "no summary"
            Expect.equal (Alarms.countAll a) { Active = 0; Unacknowledged = 0; Worst = None } "no counts"
            Expect.equal a.Journal [] "no journal"
        testCase "the summary puts what needs a person first, then the more important, then the newer" <| fun () ->
            // 1 s: a low-priority alarm, 2 s: a critical one, 3 s: a medium one; the low one is acknowledged at 3.5 s
            let a = run [ (1.0, [ "FI-501", 750.0 ]); (2.0, [ "FI-501", 750.0; "TI-301", 85.0 ]); (3.0, [ "FI-501", 750.0; "TI-301", 85.0; "LI-302", 90.0 ]) ]
            let a = Alarms.acknowledge 3.5 "FI-501" a
            Expect.equal (ids a (Alarms.summary a)) [ "TI-301"; "LI-302"; "FI-501" ] "critical, medium, then the one that is acknowledged"
            Expect.equal (Alarms.countAll a) { Active = 3; Unacknowledged = 2; Worst = Some Priority.Critical } "three active, two to acknowledge"
        testCase "the counts of an area and of a priority look only at theirs" <| fun () ->
            let a = run [ (1.0, [ "TI-301", 85.0; "LI-302", 90.0; "PI-101", 80.0 ]) ]
            Expect.equal (Alarms.countArea "Milling" a) { Active = 2; Unacknowledged = 2; Worst = Some Priority.Critical } "milling"
            Expect.equal (Alarms.countArea "Crushing" a) { Active = 1; Unacknowledged = 1; Worst = Some Priority.High } "crushing"
            Expect.equal (Alarms.countArea "Thickening" a) { Active = 0; Unacknowledged = 0; Worst = None } "thickening is quiet"
            Expect.equal (Alarms.countPriority Priority.Medium a).Active 1 "one of medium priority"
        testCase "acknowledging all, and an alarm that returns: it is over when acknowledged, and waits for a person when it was not" <| fun () ->
            let a = run [ (1.0, [ "TI-301", 85.0 ]); (2.0, [ "TI-301", 85.0; "LI-302", 90.0 ]) ]
            let a = Alarms.acknowledge 2.5 "TI-301" a
            // both values come back at 3 s: the acknowledged alarm is cleared, the other waits for a person
            let a = Alarms.step 3.0 (readings []) [||] a
            Expect.equal (ids a (Alarms.summary a)) [ "LI-302" ] "only the one nobody saw"
            Expect.equal (Alarms.countAll a) { Active = 0; Unacknowledged = 1; Worst = None } "returned, still to be acknowledged"
            let a = Alarms.acknowledgeAll 4.0 a
            Expect.equal (Alarms.summary a) [] "all done"
        testCase "the journal tells what happened, newest first, and a shelved alarm tells nothing but is kept" <| fun () ->
            let a = run [ (1.0, [ "TI-301", 85.0 ]); (2.0, [ "TI-301", 95.0 ]) ]
            Expect.equal (a.Journal |> List.map (fun e -> (e.Tag, string e.Kind, string e.Level))) [ ("TI-301", "Escalated", "HighHigh"); ("TI-301", "Raised", "High") ] "raised, then escalated"
            let a = Alarms.shelve "LI-302" a
            let a = Alarms.step 3.0 (readings [ "TI-301", 95.0; "LI-302", 90.0 ]) [||] a
            Expect.equal (ids a (Alarms.summary a)) [ "TI-301" ] "the shelved one is not in the summary"
            Expect.equal (ids a (Alarms.shelved a)) [ "LI-302" ] "but it is known"
            Expect.equal (a.Journal |> List.exists (fun e -> e.Tag = "LI-302")) false "and it said nothing"
            let a = Alarms.unshelve "LI-302" a
            Expect.equal (ids a (Alarms.summary a)) [ "TI-301"; "LI-302" ] "back, with the state it kept"
        testCase "a bad reading is an alarm of its own, and the journal keeps only its limit" <| fun () ->
            let a = Alarms.step 1.0 (readings []) (plant |> Array.mapi (fun i _ -> if i = 2 then Bad else Good)) (Alarms.create plant)
            Expect.equal (a.States.[2].Level) Fault "the instrument has failed"
            let mutable busy = Alarms.create plant
            for k in 0 .. 999 do
                busy <- Alarms.step (float k) (readings [ "TI-301", (if k % 2 = 0 then 85.0 else 60.0) ]) [||] busy
            Expect.equal busy.Journal.Length Alarms.journalLimit "no more than the limit is kept"
        testCase "the history of a tag is the chain of that tag, newest first, and a version someone holds stays as it was" <| fun () ->
            let a = run [ (1.0, [ "TI-301", 85.0 ]); (2.0, [ "TI-301", 85.0; "LI-302", 90.0 ]); (3.0, [ "TI-301", 95.0; "LI-302", 90.0 ]) ]
            Expect.equal (Alarms.history "TI-301" a |> List.map (fun e -> string e.Kind, string e.Level)) [ "Escalated", "HighHigh"; "Raised", "High" ] "the tag's own two entries"
            Expect.equal (Alarms.history "LI-302" a |> List.length) 1 "the other tag's one"
            Expect.equal (Alarms.history "FI-501" a) [] "a tag that had nothing to say"
            Expect.equal (Alarms.history "nobody" a) [] "a tag that is not in the plant"
            let before = a.Journal.Length
            let later = Alarms.acknowledgeAll 4.0 a
            Expect.equal (a.Journal.Length, later.Journal.Length > before) (before, true) "the version that was held did not change"
        testCase "a plant that runs for long does not grow the journal for ever: it is rebuilt from the newest entries, and the history of a tag stays right" <| fun () ->
            let mutable busy = Alarms.create plant
            for k in 0 .. 9999 do
                busy <- Alarms.step (float k) (readings [ "TI-301", (if k % 2 = 0 then 85.0 else 60.0) ]) [||] busy
            let kept = FSharp.Wasm.Persist.Journal.count busy.Log
            Expect.isTrue (kept <= 2 * Alarms.retention) "never more than twice the retention"
            Expect.isTrue (kept >= Alarms.retention) "never fewer than the retention"
            Expect.equal (Alarms.history "TI-301" busy |> List.length) kept "every entry is of that tag, and all of them are on its chain"
            Expect.equal (Alarms.history "TI-301" busy |> List.truncate 3 |> List.map (fun e -> e.Time)) [ 9999.0; 9998.0; 9997.0 ] "the newest first"
        testCase "the fraction of a tag is where its value lies on the range of the instrument" <| fun () ->
            Expect.equal (Tag.fraction plant.[1] 60.0) 0.5 "half"
            Expect.equal (Tag.fraction plant.[1] 200.0) 1.0 "above"
            Expect.equal (Tag.fraction plant.[1] -5.0) 0.0 "below"
    ]

let suites = [ level; alarm; historian; alarms ]
