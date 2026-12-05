namespace FSharp.Wasm.Scada.Mining

open FSharp.Wasm.Telemetry

/// The areas of the concentrator in the order the ore flows through them (which is also the order of the menu).
module Areas =
    [<Literal>]
    let Crushing = "Crushing"
    [<Literal>]
    let Milling = "Milling"
    [<Literal>]
    let Flotation = "Flotation"
    [<Literal>]
    let Thickening = "Thickening"
    [<Literal>]
    let Utilities = "Utilities"

    let all : string list = [ Crushing; Milling; Flotation; Thickening; Utilities ]

/// A motor of the plant with the starter that drives it: what it is, where it is, its rated power, how long it takes to come up to speed, and whether its speed is set (a drive) or it runs at the speed of the
/// mains.  The alarm of its protection has the priority.
type Drive =
    { Id: string
      Name: string
      Area: string
      Kw: float
      /// Seconds to come up to speed (the time constant).
      Spin: float
      Variable: bool
      Priority: Priority }

/// The drives, by index.  The index is the position in the process image of the controller as well (`%IX{i}.0` is the running feedback of drive i), and what the field arrays are indexed by.
module Drives =
    [<Literal>]
    let AF101 = 0
    [<Literal>]
    let CR101 = 1
    [<Literal>]
    let CV101 = 2
    [<Literal>]
    let RF201 = 3
    [<Literal>]
    let CV201 = 4
    [<Literal>]
    let SAG201 = 5
    [<Literal>]
    let BM202 = 6
    [<Literal>]
    let PU201A = 7
    [<Literal>]
    let PU201B = 8
    [<Literal>]
    let AG301 = 9
    [<Literal>]
    let BL301 = 10
    [<Literal>]
    let PU301 = 11
    [<Literal>]
    let TH401 = 12
    [<Literal>]
    let TH402 = 13
    [<Literal>]
    let PU401 = 14
    [<Literal>]
    let PU402 = 15
    [<Literal>]
    let WP501 = 16
    [<Literal>]
    let CP501 = 17

    let private d id name area kw spin variable priority : Drive =
        { Id = id; Name = name; Area = area; Kw = kw; Spin = spin; Variable = variable; Priority = priority }

    let all : Drive[] =
        [| d "AF-101" "Apron feeder" Areas.Crushing 90.0 4.0 true Priority.Medium
           d "CR-101" "Primary gyratory crusher" Areas.Crushing 450.0 12.0 false Priority.High
           d "CV-101" "Crusher discharge conveyor" Areas.Crushing 160.0 8.0 false Priority.Medium
           d "RF-201" "Reclaim feeder" Areas.Milling 55.0 4.0 true Priority.Medium
           d "CV-201" "SAG mill feed conveyor" Areas.Milling 200.0 8.0 false Priority.Medium
           d "SAG-201" "SAG mill" Areas.Milling 9500.0 25.0 false Priority.Critical
           d "BM-202" "Ball mill" Areas.Milling 5200.0 20.0 false Priority.Critical
           d "PU-201A" "Cyclone feed pump A" Areas.Milling 600.0 6.0 true Priority.High
           d "PU-201B" "Cyclone feed pump B" Areas.Milling 600.0 6.0 true Priority.High
           d "AG-301" "Conditioning agitator" Areas.Flotation 75.0 6.0 false Priority.Medium
           d "BL-301" "Flotation air blower" Areas.Flotation 250.0 10.0 true Priority.High
           d "PU-301" "Rougher feed pump" Areas.Flotation 160.0 5.0 true Priority.High
           d "TH-401" "Concentrate thickener rake" Areas.Thickening 30.0 10.0 false Priority.High
           d "TH-402" "Tailings thickener rake" Areas.Thickening 55.0 10.0 false Priority.High
           d "PU-401" "Concentrate underflow pump" Areas.Thickening 45.0 5.0 true Priority.Medium
           d "PU-402" "Tailings underflow pump" Areas.Thickening 110.0 5.0 true Priority.Medium
           d "WP-501" "Process water pump" Areas.Utilities 250.0 6.0 false Priority.High
           d "CP-501" "Plant air compressor" Areas.Utilities 160.0 8.0 false Priority.Medium |]

    let count : int = all.Length

    let tryIndex (id: string) : int option = all |> Array.tryFindIndex (fun d -> d.Id = id)

    /// The name of a drive in the controller's text: `AF-101` is `AF101`.
    let stName (d: Drive) : string = d.Id.Replace("-", "")

    let ofArea (area: string) : int list = [ for i in 0 .. count - 1 do if all.[i].Area = area then yield i ]
