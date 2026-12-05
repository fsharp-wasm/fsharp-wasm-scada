namespace FSharp.Wasm.Scada.Mining

open System

/// A stirred tank of slurry: the ore (t) and the water (m³) in it.  What leaves takes the tank's own mix, so the density of a tank follows from what was put in and what was taken out.
type Tank = { Solids: float; Water: float }

module Tank =
    /// The density of the ore, t/m³.
    let rock : float = 2.8

    let empty : Tank = { Solids = 0.0; Water = 0.0 }

    let volume (t: Tank) : float = t.Solids / rock + t.Water

    /// Per cent of the weight that is ore (what a density meter reports).
    let percentSolids (t: Tank) : float =
        if t.Solids + t.Water <= 1.0e-9 then 0.0 else 100.0 * t.Solids / (t.Solids + t.Water)

    let add (solids: float) (water: float) (t: Tank) : Tank = { Solids = t.Solids + solids; Water = t.Water + water }

    /// What a pump of `q` m³/h takes out of the tank in `dt` seconds, as (solids, water); never more than nine tenths of what is in the tank at once.
    let draw (q: float) (dt: float) (t: Tank) : float * float =
        let v = volume t
        if v <= 1.0e-6 then (0.0, 0.0)
        else
            let share = min 0.9 (max 0.0 (q * dt / 3600.0 / v))
            (t.Solids * share, t.Water * share)

    let remove (solids: float, water: float) (t: Tank) : Tank = { Solids = max 0.0 (t.Solids - solids); Water = max 0.0 (t.Water - water) }

/// What goes wrong in the field now and then.  The operator has to find out from the screen, which is what the simulator panel is for.
type Fault =
    | CrusherJam
    | PumpFailure
    | CycloneBlock
    | BlowerTrip
    | FlocculantLoss
    | WaterLoss

module Fault =
    let all : Fault list = [ CrusherJam; PumpFailure; CycloneBlock; BlowerTrip; FlocculantLoss; WaterLoss ]

    let name (f: Fault) : string =
        match f with
        | CrusherJam -> "Crusher jam"
        | PumpFailure -> "Cyclone feed pump A fails"
        | CycloneBlock -> "Cyclone blocked"
        | BlowerTrip -> "Air blower trips"
        | FlocculantLoss -> "Flocculant lost"
        | WaterLoss -> "Raw water lost"

    /// What it is, in the words of the shift report.
    let detail (f: Fault) : string =
        match f with
        | CrusherJam -> "Oversize rock bridges the crusher: the current climbs and the protection trips it."
        | PumpFailure -> "A bearing of the duty pump seizes: it trips, and the standby has to take over."
        | CycloneBlock -> "A cyclone apex blocks: pressure rises and the overflow turns coarse."
        | BlowerTrip -> "The blower of the flotation cells trips: the froth collapses and the recovery with it."
        | FlocculantLoss -> "The dosing of the thickeners stops: the solids do not settle and the rakes load up."
        | WaterLoss -> "The raw water line fails: the process water tank drains."

    /// Seconds until the field crew has put it right.
    let duration (f: Fault) : float =
        match f with
        | CrusherJam -> 90.0
        | PumpFailure -> 240.0
        | CycloneBlock -> 300.0
        | BlowerTrip -> 150.0
        | FlocculantLoss -> 420.0
        | WaterLoss -> 3600.0

/// The state of the motor and its starter.
type DriveState =
    { /// The contactor is told to close.
      Cmd: bool
      /// The speed asked for, 0 to 1 (of a drive; a motor on the mains runs at 1).
      Ref: float
      /// The speed, 0 to 1.
      Speed: float
      /// Seconds the motor has been above its overload limit.
      Heat: float
      /// The protection has opened the contactor: it stays open until someone resets it.
      Tripped: bool }

/// What the controller (and the operator, through it) gives the field: the starters, the drives' speeds, the valves, the dosing, and the reset of the protections.
type Inputs =
    { Run: bool[]
      Ref: float[]
      /// Valves, 0 to 1 open.
      MillWater: float
      SumpWater: float
      RoughValve: float
      CleanValve: float
      Makeup: float
      /// Collector and flocculant, g of reagent per t of ore.
      Collector: float
      Flocculant: float
      /// The compressor is loaded (it compresses) and not idling.
      AirLoad: bool
      Reset: bool }

/// The plant: everything that has mass or momentum, so that a step is a function of the step before.  The quantities that are read off it (a flow, a power, a density) are functions of it below,
/// and not stored a second time.
type Field =
    { Time: float
      Drives: DriveState[]
      /// The faults that are in the field, with the time each began.
      Faults: (Fault * float) list
      // crushing
      Rom: float
      Belt1: float
      Stock: float
      Belt2: float
      // milling
      Sag: float
      Sump: Tank
      Ball: Tank
      // flotation
      Cond: Tank
      Rough: Tank
      Clean: Tank
      // thickening
      ConcBed: float
      TailBed: float
      // utilities
      WaterTank: float
      Header: float
      Air: float
      /// What the controller dosed last (what the reading of the dosing is).
      Collector: float
      Flocculant: float
      /// What the controller gave the field in the last step: the valves and the dosing are read from it.
      Applied: Inputs
      // the books: what came in and what left, in t of ore
      Fed: float
      Shipped: float
      Tailed: float
      Milled: float
      Kwh: float }

module Process =
    // ── the plant's sizes ──
    let romCap = 500.0
    let stockCap = 6000.0
    let sagFull = 250.0
    let sumpCap = 130.0
    let condCap = 300.0
    let roughCap = 400.0
    let cleanCap = 120.0
    let concBedCap = 24.0
    let tailBedCap = 800.0
    let waterCap = 300.0
    let afCap = 1100.0
    let crusherCap = 1300.0
    let reclaimCap = 900.0
    let pumpCap = 2800.0
    let belt1Tau = 45.0
    let belt2Tau = 20.0
    let ballTau = 30.0
    let sagK = 5.0
    let sagPmax = 12000.0
    let concPumpCap = 45.0
    let tailPumpCap = 950.0
    let blowerCap = 80.0

    /// The step of the model in seconds: what the controller's scan is as well.
    let stepSeconds = 0.5

    let clamp (lo: float) (hi: float) (x: float) : float = if x < lo then lo elif x > hi then hi else x

    /// One step of a first-order lag.
    let lag (x: float) (target: float) (tau: float) (dt: float) : float = x + (target - x) * (1.0 - exp (-dt / tau))

    let private square (x: float) : float = x * x

    let speed (f: Field) (i: int) : float = f.Drives.[i].Speed

    let has (fault: Fault) (f: Field) : bool = f.Faults |> List.exists (fun (k, _) -> k = fault)

    // ── crushing ──

    /// The ore that comes from the pit in t/h: haul trucks in convoys, so it rises and falls.
    let oreSupply (time: float) : float = 760.0 + 140.0 * sin (time / 700.0) + 60.0 * sin (time / 130.0)

    let crusherOpen (f: Field) : bool = speed f Drives.CR101 > 0.9 && not (has CrusherJam f)

    /// What the apron feeder pulls from the bin, t/h; it cannot put more into the crusher than the crusher takes.
    let feederRate (f: Field) : float = if f.Rom > 0.5 then speed f Drives.AF101 * afCap else 0.0

    /// What goes through the crusher, t/h.
    let crushed (f: Field) : float = if crusherOpen f then min (feederRate f) crusherCap else 0.0

    let crusherKw (f: Field) : float =
        if has CrusherJam f && speed f Drives.CR101 > 0.5 then 650.0 else 120.0 * speed f Drives.CR101 + 0.30 * crushed f

    let belt1Rate (f: Field) : float = speed f Drives.CV101 * f.Belt1 * 3600.0 / belt1Tau

    let reclaimRate (f: Field) : float = if f.Stock > 1.0 then speed f Drives.RF201 * reclaimCap else 0.0

    let belt2Rate (f: Field) : float = speed f Drives.CV201 * f.Belt2 * 3600.0 / belt2Tau

    // ── milling ──

    /// The load of the SAG mill, per cent of its full charge.
    let sagLoad (f: Field) : float = 100.0 * f.Sag / sagFull

    let sagOut (f: Field) : float = speed f Drives.SAG201 * f.Sag * sagK

    /// The power of the SAG mill: it rises with the charge, and falls again when the mill is overloaded.
    let sagKw (f: Field) : float =
        let s = speed f Drives.SAG201
        s * (400.0 + sagPmax * f.Sag / (f.Sag + 90.0) * (1.0 - 0.5 * max 0.0 ((sagLoad f - 85.0) / 25.0)))

    let ballKw (f: Field) : float =
        speed f Drives.BM202 * (3900.0 + 1300.0 * min 1.0 (f.Ball.Solids / 14.0))

    let pumpFlow (f: Field) : float = (speed f Drives.PU201A + speed f Drives.PU201B) * pumpCap

    let waterAvailable (f: Field) : float = clamp 0.0 1.0 (f.Header / 4.5)

    let millWaterFlow (f: Field) (inp: Inputs) : float =
        if speed f Drives.SAG201 > 0.5 then inp.MillWater * 600.0 * waterAvailable f else 0.0

    let sumpWaterFlow (f: Field) (inp: Inputs) : float = inp.SumpWater * 1500.0 * waterAvailable f

    /// What the cyclone gauge says, kPa.
    let cycloneKpa (f: Field) : float =
        let q = pumpFlow f
        2.42e-5 * q * q + (if has CycloneBlock f && q > 100.0 then 70.0 else 0.0)

    let sumpDensity (f: Field) : float = Tank.percentSolids f.Sump

    /// The share of the solids that goes to the underflow, and back to the ball mill.
    let underflowShare (f: Field) : float =
        clamp 0.3 0.9 (0.70 + 0.0003 * (cycloneKpa f - 115.0) + 0.004 * (sumpDensity f - 62.0) - (if has CycloneBlock f then 0.12 else 0.0))

    /// The size that 80 per cent of the overflow is finer than, µm.
    let p80 (f: Field) : float =
        clamp 60.0 320.0 (150.0 - 0.35 * (cycloneKpa f - 115.0) + 3.0 * (sumpDensity f - 62.0) + (if has CycloneBlock f then 45.0 else 0.0))

    // ── flotation ──

    let airFlow (f: Field) : float = speed f Drives.BL301 * blowerCap

    let feedGrade (time: float) : float = 0.62 + 0.08 * sin (time / 2400.0)

    /// The share of the copper that floats.
    let recovery (f: Field) : float =
        let grind = clamp 0.3 1.0 (1.0 - square ((p80 f - 100.0) / 220.0))
        let reagent = 1.0 - exp (-f.Collector / 9.0)
        let air = clamp 0.05 1.0 (airFlow f / 55.0)
        let conditioned = if speed f Drives.AG301 > 0.5 then 1.0 else 0.6
        0.97 * grind * reagent * air * conditioned

    let concentrateGrade (f: Field) : float = 26.0 + 3.0 * clamp 0.05 1.0 (airFlow f / 55.0)

    /// The ore that the rougher pump takes out of the conditioning tank, t/h.
    let flotationFeed (f: Field) : float =
        let (s, _) = Tank.draw (speed f Drives.PU301 * 2400.0) 1.0 f.Cond
        s * 3600.0

    /// The concentrate that floats, t/h.
    let concentrateRate (f: Field) : float = flotationFeed f * feedGrade f.Time / concentrateGrade f * recovery f

    /// The grade of what is left, per cent copper.
    let tailsGrade (f: Field) : float =
        let g = feedGrade f.Time
        g * (1.0 - recovery f) / (1.0 - g * recovery f / concentrateGrade f)

    // ── thickening ──

    let settling (f: Field) : float = if has FlocculantLoss f then 0.3 else clamp 0.3 1.0 (f.Flocculant / 18.0)

    let concBedLevel (f: Field) : float = 6.0 * f.ConcBed / concBedCap
    let tailBedLevel (f: Field) : float = 8.0 * f.TailBed / tailBedCap

    /// The torque of a rake, per cent of its rating; a bed that does not settle is heavier to turn.
    let torque (f: Field) (drive: int) (bed: float) : float =
        speed f drive * (12.0 + 58.0 * clamp 0.0 1.5 bed) * (if has FlocculantLoss f then 1.7 else 1.0)

    let concTorque (f: Field) : float = torque f Drives.TH401 (f.ConcBed / concBedCap)
    let tailTorque (f: Field) : float = torque f Drives.TH402 (f.TailBed / tailBedCap)

    let concUnderflow (f: Field) : float = min (speed f Drives.PU401 * concPumpCap) (f.ConcBed * 3600.0 / stepSeconds)
    let tailUnderflow (f: Field) : float = min (speed f Drives.PU402 * tailPumpCap) (f.TailBed * 3600.0 / stepSeconds)

    /// The density of a thickener's underflow, per cent solids: a bed that settles well is thick.
    let underflowDensity (f: Field) (bed: float) (cap: float) (thin: float) : float =
        thin + 22.0 * settling f * clamp 0.0 1.0 (bed / (0.45 * cap))

    // ── utilities ──

    let waterLevel (f: Field) : float = 100.0 * f.WaterTank / waterCap

    // ── loads ──

    /// The load of a drive, as a fraction of its rating: what its current says, and what its protection watches.
    let load (f: Field) (i: int) : float =
        let s = speed f i
        match i with
        | Drives.AF101 -> s * (0.4 + 0.4 * min 1.0 (f.Rom / 100.0))
        | Drives.CR101 -> crusherKw f / Drives.all.[i].Kw
        | Drives.CV101 -> s * (0.35 + 0.45 * belt1Rate f / 1400.0)
        | Drives.RF201 -> s * 0.8
        | Drives.CV201 -> s * (0.35 + 0.45 * belt2Rate f / 900.0)
        | Drives.SAG201 -> sagKw f / Drives.all.[i].Kw
        | Drives.BM202 -> ballKw f / Drives.all.[i].Kw
        | Drives.PU201A | Drives.PU201B -> s * (0.15 + 0.7 * s * s)
        | Drives.AG301 -> s * 0.75
        | Drives.BL301 -> s * (0.2 + 0.7 * s * s)
        | Drives.PU301 -> s * (0.2 + 0.65 * s * s)
        | Drives.TH401 -> concTorque f / 100.0
        | Drives.TH402 -> tailTorque f / 100.0
        | Drives.PU401 | Drives.PU402 -> s * (0.2 + 0.6 * s)
        | Drives.WP501 -> s * (0.6 + 0.3 * min 1.0 ((f.Header) / 6.0))
        | _ -> s * 0.85

    /// The power of the plant, kW.
    let totalKw (f: Field) : float = Drives.all |> Array.mapi (fun i d -> load f i * d.Kw) |> Array.sum

    /// All the ore that is in the plant, t.
    let solids (f: Field) : float =
        f.Rom + f.Belt1 + f.Stock + f.Belt2 + f.Sag + f.Sump.Solids + f.Ball.Solids + f.Cond.Solids + f.Rough.Solids + f.Clean.Solids + f.ConcBed + f.TailBed

    // ── the start ──

    /// Nothing commanded: every starter open, every valve shut.
    let idle : Inputs =
        { Run = Array.create Drives.count false
          Ref = Array.create Drives.count 0.0
          MillWater = 0.0; SumpWater = 0.0; RoughValve = 0.0; CleanValve = 0.0; Makeup = 0.0
          Collector = 25.0; Flocculant = 20.0; AirLoad = false; Reset = false }

    let private drive : DriveState = { Cmd = false; Ref = 0.0; Speed = 0.0; Heat = 0.0; Tripped = false }

    /// The plant at rest as a shift finds it after a short stop: the pile and the bin part full, the charge still in the mills, slurry in the tanks, the beds settled.
    let initial : Field =
        { Time = 0.0
          Drives = Array.create Drives.count drive
          Faults = []
          Rom = 280.0
          Belt1 = 0.0
          Stock = 3300.0
          Belt2 = 0.0
          Sag = 135.0
          Sump = { Solids = 75.0; Water = 46.0 }
          Ball = { Solids = 14.0; Water = 6.0 }
          Cond = { Solids = 85.0; Water = 140.0 }
          Rough = { Solids = 60.0; Water = 190.0 }
          Clean = { Solids = 2.0; Water = 60.0 }
          ConcBed = 12.0
          TailBed = 400.0
          WaterTank = 210.0
          Header = 0.0
          Air = 7.0
          Collector = 25.0
          Flocculant = 20.0
          Applied = idle
          Fed = 0.0
          Shipped = 0.0
          Tailed = 0.0
          Milled = 0.0
          Kwh = 0.0 }

    /// The ore that is in the plant at the start, to be counted as fed.
    let fedAtStart (f: Field) : Field = { f with Fed = solids f }

    // ── a step ──

    let private failed (f: Field) (i: int) : bool =
        (i = Drives.PU201A && has PumpFailure f) || (i = Drives.BL301 && has BlowerTrip f)

    /// The starter of drive `i` for `dt` seconds: the speed follows the command, the protection trips when the load stays high, and a reset puts it right if the cause is gone.
    let private spin (dt: float) (inp: Inputs) (f: Field) (i: int) (s: DriveState) : DriveState =
        let d = Drives.all.[i]
        let broken = failed f i
        let tripped = s.Tripped || broken
        let reset = inp.Reset && not broken && load f i < 1.1
        let tripped = tripped && not reset
        let run = inp.Run.[i] && not tripped
        let reference = if d.Variable then clamp 0.0 1.0 inp.Ref.[i] else 1.0
        let target = if run then reference else 0.0
        let sp = lag s.Speed target d.Spin dt
        let sp = if sp < 0.001 && target = 0.0 then 0.0 else sp
        let heat = if reset then 0.0 elif load f i > 1.25 then s.Heat + dt else max 0.0 (s.Heat - dt)
        { Cmd = inp.Run.[i]; Ref = reference; Speed = sp; Heat = heat; Tripped = tripped || heat >= 4.0 }

    /// The faults that began, and the ones the field crew has cleared by now.
    let private ageFaults (time: float) (f: Field) : (Fault * float) list =
        f.Faults |> List.filter (fun (k, since) -> time - since < Fault.duration k)

    /// A fault begins now (one that is in the field already is not begun again).
    let inject (fault: Fault) (f: Field) : Field = if has fault f then f else { f with Faults = (fault, f.Time) :: f.Faults }

    /// The crew has put it right.
    let clear (fault: Fault) (f: Field) : Field = { f with Faults = f.Faults |> List.filter (fun (k, _) -> k <> fault) }

    /// The plant for `dt` seconds (0.5 is what the model is written for; a larger one is stable for the time constants it has, down to a few seconds).
    let step (dt: float) (inp: Inputs) (f: Field) : Field =
        let per = dt / 3600.0
        let time = f.Time + dt
        let drives = f.Drives |> Array.mapi (spin dt inp f)
        // what the new speeds do: read the flows off the plant as it will be
        let g = { f with Drives = drives }

        // crushing: the pit, the bin, the apron feeder, the crusher, the belt to the pile
        let fromBin = min (crushed g) (f.Rom / per)
        let supplied = if f.Rom < romCap then min (oreSupply time) ((romCap - f.Rom) / per + fromBin) else 0.0
        let rom = clamp 0.0 romCap (f.Rom + (supplied - fromBin) * per)
        let onBelt1 = min (belt1Rate g) ((stockCap - f.Stock) / per)
        let belt1 = max 0.0 (f.Belt1 + (fromBin - onBelt1) * per)
        let fromPile = min (reclaimRate g) (f.Stock / per + onBelt1)
        let stock = clamp 0.0 stockCap (f.Stock + (onBelt1 - fromPile) * per)
        let sagFeed = belt2Rate g
        let belt2 = max 0.0 (f.Belt2 + (fromPile - sagFeed) * per)

        // milling: the SAG mill discharges into the sump with the mill water, the sump feeds the cyclones, the underflow goes through the ball mill and back
        let sagOutRate = sagOut g
        let sag = max 0.0 (f.Sag + (sagFeed - sagOutRate) * per)
        let millWater = millWaterFlow g inp
        let sumpWater = sumpWaterFlow g inp
        let (bs, bw) =
            let share = min 0.9 (speed g Drives.BM202 * dt / ballTau)
            (f.Ball.Solids * share, f.Ball.Water * share)
        let (cs, cw) = Tank.draw (pumpFlow g) dt f.Sump
        let sump = f.Sump |> Tank.remove (cs, cw) |> Tank.add (sagOutRate * per + bs) ((millWater + sumpWater) * per + bw)
        let ufSolids = cs * underflowShare g
        // the underflow is a thick slurry (70 per cent): its water is what goes with it, the rest of the water goes on with the overflow
        let ufWater = min cw (ufSolids * 30.0 / 70.0)
        let ball = f.Ball |> Tank.remove (bs, bw) |> Tank.add ufSolids ufWater
        let ofSolids, ofWater = cs - ufSolids, cw - ufWater

        // flotation: the conditioning tank, the rougher pump, the cells (what floats goes to the cleaner, what does not stays in the rougher), the valves
        let cond0 = f.Cond |> Tank.add ofSolids ofWater
        let (fs, fw) = Tank.draw (speed g Drives.PU301 * 2400.0) dt cond0
        let cond = cond0 |> Tank.remove (fs, fw)
        let floated = fs * feedGrade time / concentrateGrade g * recovery g
        let froth = min fw (floated * 2.0)
        let rough0 = f.Rough |> Tank.add (fs - floated) (fw - froth)
        let clean0 = f.Clean |> Tank.add floated froth
        let (rs, rw) = Tank.draw (inp.RoughValve * 3000.0) dt rough0
        let (ks, kw) = Tank.draw (inp.CleanValve * 400.0) dt clean0
        let rough = rough0 |> Tank.remove (rs, rw)
        let clean = clean0 |> Tank.remove (ks, kw)

        // thickening: what leaves the cells settles, the underflow pumps take the beds out
        let uc = min (speed g Drives.PU401 * concPumpCap * settling g) (f.ConcBed / per)
        let ut = min (speed g Drives.PU402 * tailPumpCap * settling g) (f.TailBed / per)
        let concBed = max 0.0 (f.ConcBed + ks - uc * per)
        let tailBed = max 0.0 (f.TailBed + rs - ut * per)
        let recovered = 0.75 * (rw + kw)

        // utilities: the water tank, the header, the air
        let demand = if speed g Drives.WP501 > 0.5 then millWater + sumpWater + 120.0 else 0.0
        let makeup = if has WaterLoss f then 0.0 else inp.Makeup * 700.0
        let tank = clamp 0.0 waterCap (f.WaterTank + recovered + (makeup - min demand (f.WaterTank / per)) * per)
        let header = lag f.Header (if speed g Drives.WP501 > 0.5 then 6.0 * (0.55 + 0.45 * min 1.0 (waterLevel g / 20.0)) else 0.0) 8.0 dt
        let draw = 0.012 + 0.02 * speed g Drives.BL301
        let air = clamp 0.0 9.0 (f.Air + ((if inp.AirLoad && speed g Drives.CP501 > 0.5 then 0.07 else 0.0) - draw) * dt)

        let after = { g with Time = time; Faults = ageFaults time f; Rom = rom; Belt1 = belt1; Stock = stock; Belt2 = belt2; Sag = sag; Sump = sump; Ball = ball; Cond = cond; Rough = rough; Clean = clean; ConcBed = concBed; TailBed = tailBed; WaterTank = tank; Header = header; Air = air }
        { after with
            Collector = lag f.Collector inp.Collector 20.0 dt
            Flocculant = lag f.Flocculant inp.Flocculant 20.0 dt
            Applied = inp
            Fed = f.Fed + supplied * per
            Shipped = f.Shipped + uc * per
            Tailed = f.Tailed + ut * per
            Milled = f.Milled + sagFeed * per
            Kwh = f.Kwh + totalKw after * per }
