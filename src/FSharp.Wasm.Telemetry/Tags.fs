namespace FSharp.Wasm.Telemetry

/// How much an alarm matters to the operator (ISA-18.2: the priority is what orders the alarm summary and what decides how loud and how fast the response has to be).  Qualified, because `Low`
/// and `High` are also the levels of a value.
[<RequireQualifiedAccess>]
type Priority =
    | Low
    | Medium
    | High
    | Critical

module Priority =
    /// 0 for the least, 3 for the most: what the alarm summary sorts by.
    let rank (p: Priority) : int =
        match p with
        | Priority.Low -> 0
        | Priority.Medium -> 1
        | Priority.High -> 2
        | Priority.Critical -> 3

    let name (p: Priority) : string =
        match p with
        | Priority.Low -> "Low"
        | Priority.Medium -> "Medium"
        | Priority.High -> "High"
        | Priority.Critical -> "Critical"

    let all : Priority[] = [| Priority.Critical; Priority.High; Priority.Medium; Priority.Low |]

/// One tag of the tag database: what a reading is called, where it belongs, how it is shown, the range of the instrument (what a bar or a trend axis spans) and the alarm that watches it.
/// `Id` follows the plant's tag naming (ISA-5.1: a function letter code and a loop number, `LIT-301`), and is the key everywhere else.
type Tag =
    { Id: string
      Description: string
      /// The area of the plant it belongs to: what the alarm summary filters by and what a menu item shows the worst alarm of.
      Area: string
      Unit: string
      Decimals: int
      Range: float * float
      Limits: Limits
      Priority: Priority }

module Tag =
    /// A tag with its limits and priority; `decimals` and `range` are what a screen needs to show it.
    let make (id: string) (description: string) (area: string) (unit: string) (decimals: int) (range: float * float) (limits: Limits) (priority: Priority) : Tag =
        { Id = id; Description = description; Area = area; Unit = unit; Decimals = decimals; Range = range; Limits = limits; Priority = priority }

    /// A tag nobody alarms on: a reading that is shown and trended.
    let reading (id: string) (description: string) (area: string) (unit: string) (decimals: int) (range: float * float) : Tag =
        make id description area unit decimals range Limits.none Priority.Low

    /// The limits of a value that alarms in both directions or in one: a missing limit is not watched.
    let limits (lowLow: float option) (low: float option) (high: float option) (highHigh: float option) (deadband: float) (delay: float) : Limits =
        { LowLow = lowLow; Low = low; High = high; HighHigh = highHigh; Deadband = deadband; Delay = delay }

    /// Where the value is on the instrument's range, from 0 to 1 (what a bar, a gauge or a level shows).
    let fraction (t: Tag) (v: float) : float =
        let (lo, hi) = t.Range
        if hi <= lo then 0.0 else max 0.0 (min 1.0 ((v - lo) / (hi - lo)))
