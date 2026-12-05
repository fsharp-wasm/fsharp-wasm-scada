namespace FSharp.Wasm.Scada.Mining

open FSharp.Wasm.Plc

/// One wire between the controller and the rest: its name in the program, its place in the process image, and its type.  The field and the operator write the inputs, the controller writes the outputs.
type Signal = { Name: string; Address: string; Type: string; Input: bool }

/// A control loop of the plant: a PID that holds a measurement at a set point by moving an actuator.  What the operator sees of it (its faceplate) and what the program is made of (its call) both come from this row.
type Loop =
    { Name: string
      Title: string
      /// The tag of the measurement.
      Pv: string
      /// The set point at the start, in the unit of the measurement.
      Sp: float
      /// The proportional gain in output per unit of the measurement; negative for a loop that acts the other way (the level rises, the outlet opens).
      Kp: float
      /// The integral time in seconds.
      Ti: float
      Min: float
      Max: float
      /// Where the output stands while the loop is not in control: a feeder that is not running.
      Start: float
      /// The condition under which the loop controls (a Structured Text expression); otherwise it holds `Start`.
      Enable: string
      /// What the output drives, as the program names it.
      Targets: string list
      /// What is written to a target, with `{y}` for the output of the loop.
      Expr: string
      /// What the output is (for the faceplate).
      Actuator: string }

/// A group of drives that start and stop in sequence, an area's "start" and "stop" button: the order of the stages is the order of the flow upstream (the drive that takes the ore away starts first and
/// stops last).
type Group =
    { Name: string
      Area: string
      /// The stages: the drives of one stage start together, and a stage is waited for until it runs.
      Stages: int list list
      /// The condition that has to hold for the sequence to go on (Structured Text).
      Permit: string
      /// What trips the whole sequence.
      Trip: string
      /// What stops it besides the operator.
      Stop: string }

module Control =
    let private real (x: float) : string = sprintf "%.6f" x

    let private nameOf (i: int) : string = Drives.stName Drives.all.[i]

    // ── the groups ──

    let groups : Group list =
        [ { Name = "crush"; Area = Areas.Crushing; Stages = [ [ Drives.CV101 ]; [ Drives.CR101 ]; [ Drives.AF101 ] ]
            Permit = "healthy"; Trip = "AF101_flt OR CR101_flt OR CV101_flt"; Stop = "FALSE" }
          { Name = "mill"; Area = Areas.Milling
            Stages = [ [ Drives.PU201A; Drives.PU201B ]; [ Drives.BM202 ]; [ Drives.SAG201 ]; [ Drives.CV201 ]; [ Drives.RF201 ] ]
            Permit = "healthy AND water_ok"
            Trip = "BM202_flt OR SAG201_flt OR CV201_flt OR RF201_flt OR (PU201A_flt AND PU201B_flt)"
            Stop = "(mill.level >= 2 AND NOT water_ok)" }
          { Name = "flot"; Area = Areas.Flotation; Stages = [ [ Drives.BL301 ]; [ Drives.AG301 ]; [ Drives.PU301 ] ]
            Permit = "healthy AND water_ok AND air_ok"; Trip = "BL301_flt OR AG301_flt OR PU301_flt"; Stop = "FALSE" }
          { Name = "thick"; Area = Areas.Thickening; Stages = [ [ Drives.TH401 ]; [ Drives.TH402 ]; [ Drives.PU401 ]; [ Drives.PU402 ] ]
            Permit = "healthy"; Trip = "TH401_flt OR TH402_flt OR PU401_flt OR PU402_flt"; Stop = "FALSE" }
          { Name = "util"; Area = Areas.Utilities; Stages = [ [ Drives.WP501 ]; [ Drives.CP501 ] ]
            Permit = "healthy"; Trip = "WP501_flt OR CP501_flt"; Stop = "FALSE" } ]

    let group (name: string) : Group = groups |> List.find (fun g -> g.Name = name)

    let groupOfArea (area: string) : Group = groups |> List.find (fun g -> g.Area = area)

    // ── the interlocks: what has to hold for a drive to run, besides `healthy` (the emergency stop) ──

    let private permits : (int * string) list =
        [ Drives.CR101, "CV101_fb"
          Drives.AF101, "CR101_fb AND LIT102 < 95.0 AND LIT101 > 1.0"
          Drives.PU201A, "LIT203 > 8.0"
          Drives.PU201B, "LIT203 > 8.0"
          Drives.BM202, "(PU201A_fb OR PU201B_fb) AND water_ok"
          Drives.SAG201, "BM202_fb AND LIT203 < 96.0 AND water_ok"
          Drives.CV201, "SAG201_fb"
          Drives.RF201, "CV201_fb AND LIT102 > 2.0 AND NOT sag_over"
          Drives.AG301, "BL301_fb"
          Drives.PU301, "AG301_fb AND LIT301 > 6.0"
          Drives.TH402, "TH401_fb"
          Drives.PU401, "TH401_fb AND LIT401 > 0.2"
          Drives.PU402, "TH402_fb AND LIT402 > 0.2" ]

    // ── the loops ──

    let loops : Loop list =
        [ { Name = "af"; Title = "Apron feeder: stockpile"; Pv = "LIT-102"; Sp = 55.0; Kp = 0.02; Ti = 400.0; Min = 0.25; Max = 1.0; Start = 0.6
            Enable = "AF101_fb"; Targets = [ "AF101_ref" ]; Expr = "{y}"; Actuator = "AF-101 speed" }
          { Name = "rf"; Title = "SAG mill feed: power"; Pv = "JIT-201"; Sp = 7600.0; Kp = 0.00025; Ti = 400.0; Min = 0.15; Max = 1.0; Start = 0.72
            Enable = "RF201_fb"; Targets = [ "RF201_ref" ]; Expr = "{y}"; Actuator = "RF-201 speed" }
          { Name = "pump"; Title = "Cyclone pumps: sump level"; Pv = "LIT-203"; Sp = 55.0; Kp = -0.02; Ti = 25.0; Min = 0.3; Max = 1.0; Start = 0.7
            Enable = "PU201A_fb OR PU201B_fb"; Targets = [ "PU201A_ref"; "PU201B_ref" ]; Expr = "{y}"; Actuator = "PU-201 speed" }
          { Name = "dens"; Title = "Sump dilution: density"; Pv = "DIT-201"; Sp = 62.0; Kp = -0.03; Ti = 40.0; Min = 0.0; Max = 1.0; Start = 0.5
            Enable = "mill.level >= 1"; Targets = [ "v_sump_water" ]; Expr = "SEL(mill.go, 0.0, SEL(LIT203 < 25.0, {y}, 1.0))"; Actuator = "FV-202 opening" }
          { Name = "cond"; Title = "Rougher feed pump: tank level"; Pv = "LIT-301"; Sp = 50.0; Kp = -0.02; Ti = 60.0; Min = 0.2; Max = 1.0; Start = 0.6
            Enable = "PU301_fb"; Targets = [ "PU301_ref" ]; Expr = "{y}"; Actuator = "PU-301 speed" }
          { Name = "rough"; Title = "Rougher cells: level"; Pv = "LIT-302"; Sp = 50.0; Kp = -0.02; Ti = 60.0; Min = 0.0; Max = 1.0; Start = 0.6
            Enable = "PU301_fb"; Targets = [ "v_rough" ]; Expr = "SEL(PU301_fb, 0.0, {y})"; Actuator = "LV-302 opening" }
          { Name = "clean"; Title = "Cleaner cells: level"; Pv = "LIT-303"; Sp = 50.0; Kp = -0.03; Ti = 40.0; Min = 0.0; Max = 1.0; Start = 0.4
            Enable = "PU301_fb"; Targets = [ "v_clean" ]; Expr = "SEL(PU301_fb, 0.0, {y})"; Actuator = "LV-303 opening" }
          { Name = "bc"; Title = "Concentrate thickener: bed"; Pv = "LIT-401"; Sp = 3.0; Kp = -0.15; Ti = 120.0; Min = 0.0; Max = 1.0; Start = 0.3
            Enable = "PU401_fb"; Targets = [ "PU401_ref" ]; Expr = "{y}"; Actuator = "PU-401 speed" }
          { Name = "bt"; Title = "Tailings thickener: bed"; Pv = "LIT-402"; Sp = 4.0; Kp = -0.1; Ti = 300.0; Min = 0.0; Max = 1.0; Start = 0.5
            Enable = "PU402_fb"; Targets = [ "PU402_ref" ]; Expr = "{y}"; Actuator = "PU-402 speed" }
          { Name = "wm"; Title = "Process water: make-up"; Pv = "LIT-501"; Sp = 70.0; Kp = 0.02; Ti = 120.0; Min = 0.0; Max = 1.0; Start = 0.3
            Enable = "TRUE"; Targets = [ "v_makeup" ]; Expr = "{y}"; Actuator = "FV-501 opening" } ]

    let loop (name: string) : Loop = loops |> List.find (fun l -> l.Name = name)

    // ── the process image ──

    let private bool (name: string) (address: string) (input: bool) : Signal = { Name = name; Address = address; Type = "BOOL"; Input = input }
    let private realSig (name: string) (address: string) (input: bool) : Signal = { Name = name; Address = address; Type = "REAL"; Input = input }

    let private drivesOf (f: int -> Signal list) : Signal list = [ for i in 0 .. Drives.count - 1 do yield! f i ]

    /// What the field reports: the feedback and the fault of every starter, and every instrument.
    let fieldInputs : Signal list =
        (drivesOf (fun i ->
            let n = nameOf i
            [ bool (n + "_fb") (sprintf "%%IX%d.0" i) true; bool (n + "_flt") (sprintf "%%IX%d.1" i) true ]))
        @ (Points.analog |> Array.toList |> List.mapi (fun k p -> realSig (Points.stName p.Tag.Id) (sprintf "%%ID%d" k) true))

    let private groupNames : string list = groups |> List.map (fun g -> g.Name)

    /// What the operator gives: the buttons of the groups, of the drives (manual mode, start, stop), the loops (set point, automatic, manual output), and the plant (emergency stop, reset, the reagents).
    let operatorInputs : Signal list =
        [ yield bool "estop_ok" "%IX30.0" true
          yield bool "trip_reset" "%IX30.1" true
          for (k, g) in List.indexed groupNames do
              yield bool ("cmd_" + g + "_start") (sprintf "%%IX%d.0" (31 + k)) true
              yield bool ("cmd_" + g + "_stop") (sprintf "%%IX%d.1" (31 + k)) true
          yield! drivesOf (fun i ->
                    let n = nameOf i
                    [ bool (n + "_man") (sprintf "%%IX%d.0" (40 + i)) true
                      bool (n + "_start") (sprintf "%%IX%d.1" (40 + i)) true
                      bool (n + "_stop") (sprintf "%%IX%d.2" (40 + i)) true ])
          for (k, l) in List.indexed loops do
              yield bool (l.Name + "_auto") (sprintf "%%IX%d.0" (70 + k)) true
              yield realSig (l.Name + "_sp") (sprintf "%%ID%d" (100 + 2 * k)) true
              yield realSig (l.Name + "_yman") (sprintf "%%ID%d" (101 + 2 * k)) true
          yield realSig "sp_collector" "%ID200" true
          yield realSig "sp_flocc" "%ID201" true
          yield realSig "sp_air" "%ID202" true
          yield realSig "sp_mw_ratio" "%ID203" true ]

    /// What the controller gives: the starters (and whether the sequence wants them and the interlock lets them), the speeds, the valves, the dosing, and the state of the groups and of the loops.
    let outputs : Signal list =
        [ yield! drivesOf (fun i ->
                    let n = nameOf i
                    [ yield bool (n + "_run") (sprintf "%%QX%d.0" i) false
                      yield bool (n + "_want") (sprintf "%%QX%d.1" i) false
                      yield bool (n + "_ok") (sprintf "%%QX%d.2" i) false
                      if Drives.all.[i].Variable then yield realSig (n + "_ref") (sprintf "%%QD%d" i) false ])
          for n in [ "v_mill_water"; "v_sump_water"; "v_rough"; "v_clean"; "v_makeup"; "o_collector"; "o_flocc" ] do
              yield realSig n (sprintf "%%QD%d" (30 + (List.findIndex ((=) n) [ "v_mill_water"; "v_sump_water"; "v_rough"; "v_clean"; "v_makeup"; "o_collector"; "o_flocc" ]))) false
          yield bool "air_load" "%QX30.0" false
          yield bool "reset_out" "%QX30.1" false
          yield bool "sag_over" "%QX30.2" false
          for (k, g) in List.indexed groupNames do
              yield bool (g + "_go") (sprintf "%%QX%d.0" (31 + k)) false
              yield bool (g + "_fault") (sprintf "%%QX%d.1" (31 + k)) false
              yield { Name = g + "_level"; Address = sprintf "%%QW%d" k; Type = "INT"; Input = false }
          for (k, l) in List.indexed loops do
              yield realSig (l.Name + "_y") (sprintf "%%QD%d" (50 + k)) false ]

    let signals : Signal list = fieldInputs @ operatorInputs @ outputs

    let find (name: string) : Signal = signals |> List.find (fun s -> s.Name = name)

    // ── the program ──

    let private declare (s: Signal) : string = "    " + s.Name + " AT " + s.Address + " : " + s.Type + ";"

    let private blocks : string =
        """
FUNCTION_BLOCK Motor
VAR_INPUT want, manual, start, stop, permit, flt : BOOL; END_VAR
VAR_OUTPUT run : BOOL; END_VAR
VAR latch : BOOL; END_VAR
    IF manual THEN
        IF start THEN latch := TRUE; END_IF;
        IF stop OR flt OR NOT permit THEN latch := FALSE; END_IF;
        run := latch AND permit AND NOT flt;
    ELSE
        latch := FALSE;
        run := want AND permit AND NOT flt;
    END_IF;
END_FUNCTION_BLOCK

(* A sequence starts the stages of a group one after the other (each when the one before runs), and stops them in the other order.  A trip of any drive takes the whole group down. *)
FUNCTION_BLOCK Sequence
VAR_INPUT start, stop, trip, permit, f1, f2, f3, f4, f5 : BOOL; count : INT; step : TIME; END_VAR
VAR_OUTPUT e1, e2, e3, e4, e5, go, faulted : BOOL; level : INT; END_VAR
VAR t : TON; up, down, ready : BOOL; END_VAR
    IF start THEN go := TRUE; faulted := FALSE; END_IF;
    IF stop THEN go := FALSE; END_IF;
    IF trip THEN go := FALSE; faulted := TRUE; END_IF;
    ready := (level = 0) OR (level = 1 AND f1) OR (level = 2 AND f2) OR (level = 3 AND f3) OR (level = 4 AND f4) OR (level = 5 AND f5);
    up := go AND level < count AND ready AND permit;
    down := (NOT go) AND level > 0;
    t(IN := (up OR down) AND NOT t.Q, PT := step);
    IF t.Q THEN
        IF up THEN level := level + 1; ELSIF down THEN level := level - 1; END_IF;
    END_IF;
    e1 := level >= 1; e2 := level >= 2; e3 := level >= 3; e4 := level >= 4; e5 := level >= 5;
END_FUNCTION_BLOCK
"""

    let private stageFeedback (stage: int list) : string =
        stage |> List.map (fun i -> nameOf i + "_fb") |> String.concat " OR "

    let private sequenceCall (g: Group) : string =
        let fb = g.Stages |> List.mapi (fun k s -> ", f" + string (k + 1) + " := " + stageFeedback s) |> String.concat ""
        "    " + g.Name + "(start := cmd_" + g.Name + "_start, stop := cmd_" + g.Name + "_stop OR NOT healthy OR " + g.Stop
        + ", trip := " + g.Trip + ", permit := " + g.Permit + fb + ", count := " + string g.Stages.Length + ", step := T#8s);\n"
        + "    " + g.Name + "_go := " + g.Name + ".go; " + g.Name + "_fault := " + g.Name + ".faulted; " + g.Name + "_level := " + g.Name + ".level;"

    let private stageWants (g: Group) : string =
        g.Stages
        |> List.mapi (fun k s -> s |> List.map (fun i -> "    " + nameOf i + "_want := " + g.Name + ".e" + string (k + 1) + ";") |> String.concat "\n")
        |> String.concat "\n"

    let private loopCall (l: Loop) : string =
        let n = l.Name
        let pv = Points.stName l.Pv
        "    " + n + "_pid(PV := " + pv + ", SP := " + n + "_sp, KP := " + real l.Kp + ", TI := T#" + string (int l.Ti) + "s, TD := T#0s, YMIN := " + real l.Min + ", YMAX := " + real l.Max
        + ", MANUAL := NOT " + n + "_auto OR NOT (" + l.Enable + "), YMAN := SEL(" + l.Enable + ", " + real l.Start + ", " + n + "_yman), RESET := FALSE);\n"
        + "    " + n + "_y := " + n + "_pid.Y;\n"
        + (l.Targets |> List.map (fun t -> "    " + t + " := " + l.Expr.Replace("{y}", n + "_y") + ";") |> String.concat "\n")

    let private motorCall (i: int) : string =
        let n = nameOf i
        "    " + n + "_m(want := " + n + "_want, manual := " + n + "_man, start := " + n + "_start, stop := " + n + "_stop, permit := " + n + "_ok, flt := " + n + "_flt); " + n + "_run := " + n + "_m.run;"

    let private permitOf (i: int) : string =
        "    " + nameOf i + "_ok := healthy" + (match List.tryFind (fun (k, _) -> k = i) permits with Some(_, p) -> " AND " + p | None -> "") + ";"

    /// The text of the controller: the process image, the two blocks every drive and every group is made of, and the program that joins them.  Parts of it are written from the tables above, so that a drive
    /// or a loop that is added to a table is in the program, on the screen and in the tests at once.
    let program : string =
        let names (f: int -> string) : string = [ for i in 0 .. Drives.count - 1 -> f i ] |> String.concat ", "
        String.concat "\n"
            [ "VAR_GLOBAL"
              signals |> List.map declare |> String.concat "\n"
              "    healthy, water_ok, air_ok : BOOL;"
              "    lead_b : BOOL;"
              "END_VAR"
              blocks
              "PROGRAM Control"
              "VAR"
              "    " + (groupNames |> String.concat ", ") + " : Sequence;"
              "    " + names (fun i -> nameOf i + "_m") + " : Motor;"
              "    " + (loops |> List.map (fun l -> l.Name + "_pid") |> String.concat ", ") + " : PID;"
              "    sag_t : TON;"
              "END_VAR"
              "    healthy := estop_ok;"
              "    water_ok := WP501_fb AND PIT501 > 3.0 AND LIT501 > 8.0;"
              "    air_ok := PIT502 > 5.0;"
              "    (* the SAG mill is protected against an overload: the feed is taken away until it has ground the charge down *)"
              "    sag_t(IN := LIT201 > 90.0, PT := T#8s);"
              "    sag_over := (sag_over OR sag_t.Q) AND LIT201 >= 70.0;"
              groups |> List.map sequenceCall |> String.concat "\n"
              groups |> List.map stageWants |> String.concat "\n"
              "    (* the duty pump is A; when it trips, B takes the duty and keeps it until the group is stopped *)"
              "    lead_b := (lead_b OR PU201A_flt) AND mill.e1 AND NOT PU201B_flt;"
              "    PU201A_want := mill.e1 AND NOT lead_b;"
              "    PU201B_want := mill.e1 AND lead_b;"
              [ for i in 0 .. Drives.count - 1 -> permitOf i ] |> String.concat "\n"
              loops |> List.map loopCall |> String.concat "\n"
              "    BL301_ref := LIMIT(0.0, sp_air / 80.0, 1.0);"
              "    v_mill_water := LIMIT(0.12, WIT201 * sp_mw_ratio / 600.0, 1.0);"
              "    o_collector := sp_collector;"
              "    o_flocc := sp_flocc;"
              "    (* the compressor loads at 6.4 bar and unloads at 7.4 *)"
              "    air_load := PIT502 < 6.4 OR (air_load AND PIT502 < 7.4);"
              "    reset_out := trip_reset;"
              [ for i in 0 .. Drives.count - 1 -> motorCall i ] |> String.concat "\n"
              "END_PROGRAM"
              ""
              "TASK Scan (INTERVAL := T#500ms, PRIORITY := 1);"
              "PROGRAM Ctl WITH Scan : Control;"
              "" ]
