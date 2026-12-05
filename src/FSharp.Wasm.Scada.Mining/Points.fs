namespace FSharp.Wasm.Scada.Mining

open FSharp.Wasm.Telemetry

/// A point of the plant as the control system knows it: the tag (what it is, its range, its limits, its priority), how it is read off the field, and when its alarm means something.  A low level alarm on an
/// air blower that nobody has started is not information but noise, so an alarm is suppressed by design (ISA-18.2) while its `Enabled` is false.
type Point =
    { Tag: Tag
      Read: Field -> float
      Enabled: Field -> bool }

module Points =
    open Process

    let private always (_: Field) : bool = true

    let private commanded (drive: int) (f: Field) : bool = f.Drives.[drive].Cmd

    let private tag id description area unit decimals range limits priority : Tag = Tag.make id description area unit decimals range limits priority

    let private lim lowLow low high highHigh deadband delay : Limits = Tag.limits lowLow low high highHigh deadband delay

    let private point (t: Tag) (read: Field -> float) (enabled: Field -> bool) : Point = { Tag = t; Read = read; Enabled = enabled }

    let private pct (v: float) (cap: float) : float = 100.0 * v / cap

    let private some (x: float) : float option = Some x

    /// The instruments of the plant.
    let analog : Point[] =
        [| // ── crushing ──
           point (tag "LIT-101" "ROM bin level" Areas.Crushing "%" 0 (0.0, 100.0) (lim (some 3.0) (some 8.0) None None 2.0 5.0) Priority.Medium) (fun f -> pct f.Rom romCap) always
           point (tag "WIT-101" "Crusher throughput" Areas.Crushing "t/h" 0 (0.0, 1300.0) (lim None None (some 1150.0) None 30.0 10.0) Priority.Low) crushed always
           point (tag "JIT-101" "Crusher power" Areas.Crushing "kW" 0 (0.0, 700.0) (lim None None (some 420.0) (some 540.0) 15.0 3.0) Priority.High) crusherKw always
           point (tag "WIT-102" "CV-101 belt rate" Areas.Crushing "t/h" 0 (0.0, 1500.0) Limits.none Priority.Low) belt1Rate always
           point (tag "LIT-102" "Coarse ore stockpile" Areas.Crushing "%" 0 (0.0, 100.0) (lim (some 4.0) (some 12.0) (some 92.0) (some 97.0) 2.0 10.0) Priority.Medium) (fun f -> pct f.Stock stockCap) always
           // ── milling ──
           point (tag "WIT-201" "SAG mill feed" Areas.Milling "t/h" 0 (0.0, 1000.0) (lim None None (some 880.0) None 20.0 10.0) Priority.Low) belt2Rate always
           point (tag "JIT-201" "SAG mill power" Areas.Milling "kW" 0 (0.0, 10000.0) (lim None None (some 8300.0) (some 9100.0) 100.0 3.0) Priority.High) sagKw always
           point (tag "LIT-201" "SAG mill load" Areas.Milling "%" 0 (0.0, 100.0) (lim None None (some 82.0) (some 92.0) 2.0 5.0) Priority.High) sagLoad always
           point (tag "JIT-202" "Ball mill power" Areas.Milling "kW" 0 (0.0, 6000.0) (lim None None (some 5350.0) None 80.0 5.0) Priority.Medium) ballKw always
           point (tag "FIT-201" "Mill water" Areas.Milling "m³/h" 0 (0.0, 600.0) Limits.none Priority.Low) (fun f -> millWaterFlow f f.Applied) always
           point (tag "FIT-202" "Sump dilution water" Areas.Milling "m³/h" 0 (0.0, 1500.0) Limits.none Priority.Low) (fun f -> sumpWaterFlow f f.Applied) always
           point (tag "LIT-203" "Cyclone sump level" Areas.Milling "%" 0 (0.0, 100.0) (lim (some 6.0) (some 20.0) (some 85.0) (some 95.0) 2.0 8.0) Priority.High) (fun f -> pct (Tank.volume f.Sump) sumpCap) (commanded Drives.SAG201)
           point (tag "FIT-203" "Cyclone feed flow" Areas.Milling "m³/h" 0 (0.0, 3000.0) Limits.none Priority.Low) pumpFlow always
           point (tag "PIT-201" "Cyclone pressure" Areas.Milling "kPa" 0 (0.0, 250.0) (lim None None (some 150.0) (some 190.0) 4.0 5.0) Priority.High) cycloneKpa always
           point (tag "DIT-201" "Cyclone feed density" Areas.Milling "% solids" 1 (30.0, 75.0) (lim None (some 50.0) (some 68.0) (some 72.0) 1.0 15.0) Priority.Medium) sumpDensity (commanded Drives.SAG201)
           point (tag "AIT-201" "Overflow P80" Areas.Milling "µm" 0 (0.0, 300.0) (lim None None (some 175.0) (some 220.0) 5.0 20.0) Priority.Medium) p80 (commanded Drives.SAG201)
           // ── flotation ──
           point (tag "LIT-301" "Conditioning tank level" Areas.Flotation "%" 0 (0.0, 100.0) (lim (some 8.0) (some 25.0) (some 85.0) (some 95.0) 2.0 8.0) Priority.Medium) (fun f -> pct (Tank.volume f.Cond) condCap) (commanded Drives.PU301)
           point (tag "FIT-301" "Cell air flow" Areas.Flotation "m³/min" 0 (0.0, 90.0) (lim (some 20.0) (some 40.0) None None 2.0 8.0) Priority.High) airFlow (commanded Drives.BL301)
           point (tag "LIT-302" "Rougher cell level" Areas.Flotation "%" 0 (0.0, 100.0) (lim None (some 30.0) (some 75.0) None 2.0 8.0) Priority.Medium) (fun f -> pct (Tank.volume f.Rough) roughCap) (commanded Drives.PU301)
           point (tag "LIT-303" "Cleaner cell level" Areas.Flotation "%" 0 (0.0, 100.0) (lim None (some 30.0) (some 80.0) None 2.0 8.0) Priority.Medium) (fun f -> pct (Tank.volume f.Clean) cleanCap) (commanded Drives.PU301)
           point (tag "AIT-301" "Feed grade" Areas.Flotation "% Cu" 2 (0.0, 1.2) Limits.none Priority.Low) (fun f -> feedGrade f.Time) always
           point (tag "AIT-302" "Concentrate grade" Areas.Flotation "% Cu" 1 (0.0, 40.0) (lim None (some 25.0) None None 0.5 30.0) Priority.Medium) concentrateGrade (commanded Drives.BL301)
           point (tag "AIT-303" "Tailings grade" Areas.Flotation "% Cu" 3 (0.0, 0.5) (lim None None (some 0.12) None 0.01 30.0) Priority.High) tailsGrade (commanded Drives.PU301)
           point (tag "AIT-304" "Recovery" Areas.Flotation "%" 1 (0.0, 100.0) (lim (some 62.0) (some 78.0) None None 1.5 30.0) Priority.High) (fun f -> 100.0 * recovery f) (commanded Drives.PU301)
           point (tag "WIT-301" "Concentrate production" Areas.Flotation "t/h" 1 (0.0, 40.0) Limits.none Priority.Low) concentrateRate always
           // ── thickening ──
           point (tag "LIT-401" "Concentrate thickener bed" Areas.Thickening "m" 1 (0.0, 6.0) (lim None None (some 4.5) (some 5.4) 0.2 10.0) Priority.Medium) concBedLevel always
           point (tag "TIT-401" "Concentrate rake torque" Areas.Thickening "%" 0 (0.0, 150.0) (lim None None (some 75.0) (some 95.0) 3.0 6.0) Priority.High) concTorque always
           point (tag "DIT-401" "Concentrate underflow density" Areas.Thickening "% solids" 0 (0.0, 80.0) Limits.none Priority.Low) (fun f -> underflowDensity f f.ConcBed concBedCap 38.0) always
           point (tag "LIT-402" "Tailings thickener bed" Areas.Thickening "m" 1 (0.0, 8.0) (lim None None (some 6.0) (some 7.2) 0.2 10.0) Priority.Medium) tailBedLevel always
           point (tag "TIT-402" "Tailings rake torque" Areas.Thickening "%" 0 (0.0, 150.0) (lim None None (some 75.0) (some 95.0) 3.0 6.0) Priority.High) tailTorque always
           point (tag "DIT-402" "Tailings underflow density" Areas.Thickening "% solids" 0 (0.0, 70.0) Limits.none Priority.Low) (fun f -> underflowDensity f f.TailBed tailBedCap 33.0) always
           // ── utilities ──
           point (tag "LIT-501" "Process water tank" Areas.Utilities "%" 0 (0.0, 100.0) (lim (some 8.0) (some 25.0) (some 92.0) None 2.0 10.0) Priority.Medium) waterLevel always
           point (tag "PIT-501" "Water header pressure" Areas.Utilities "bar" 1 (0.0, 10.0) (lim (some 2.5) (some 4.0) None None 0.2 8.0) Priority.High) (fun f -> f.Header) (commanded Drives.WP501)
           point (tag "PIT-502" "Plant air pressure" Areas.Utilities "bar" 1 (0.0, 10.0) (lim (some 4.8) (some 5.8) (some 8.2) None 0.2 8.0) Priority.High) (fun f -> f.Air) always
           point (tag "JIT-501" "Plant power" Areas.Utilities "MW" 1 (0.0, 30.0) (lim None None (some 22.0) None 0.5 10.0) Priority.Low) (fun f -> totalKw f / 1000.0) always |]

    /// The alarm of a drive's protection: 1 when it has tripped.
    let private tripPoint (i: int) : Point =
        let d = Drives.all.[i]
        point (tag (d.Id + ".TRIP") (d.Name + " tripped") d.Area "" 0 (0.0, 1.0) (lim None None (some 0.5) None 0.0 0.0) d.Priority)
            (fun f -> if f.Drives.[i].Tripped then 1.0 else 0.0) always

    let drives : Point[] = Array.init Drives.count tripPoint

    /// Every point, the instruments first and then the protections of the drives.
    let all : Point[] = Array.append analog drives

    let tags : Tag[] = all |> Array.map (fun p -> p.Tag)

    /// What a point that is switched off by design (its equipment is stopped) tells the alarm system: a value inside its limits, half way between the nearest of them (or the ends of the range), so that
    /// a stopped plant is quiet and the point alarms only when it is read again.
    let neutral (p: Point) : float =
        let l = p.Tag.Limits
        let (lo, hi) = p.Tag.Range
        let floor = [ l.LowLow; l.Low ] |> List.choose id |> List.fold max lo
        let ceiling = [ l.High; l.HighHigh ] |> List.choose id |> List.fold min hi
        (floor + ceiling) * 0.5

    let tryIndex (id: string) : int option = all |> Array.tryFindIndex (fun p -> p.Tag.Id = id)

    /// The index of a point; the plant's own tag names are used only where they exist, so a name that is not one is a mistake of the program.
    let index (id: string) : int =
        match tryIndex id with
        | Some i -> i
        | None -> failwith ("no point " + id)

    /// The value of a point, read off the field.
    let read (id: string) (f: Field) : float = all.[index id].Read f

    /// The name of a tag in the controller's text: `LIT-203` is `LIT203`.
    let stName (id: string) : string = id.Replace("-", "").Replace(".", "_")
