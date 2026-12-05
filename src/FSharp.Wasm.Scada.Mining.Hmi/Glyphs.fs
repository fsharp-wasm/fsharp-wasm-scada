namespace FSharp.Wasm.Scada.Mining.Hmi

open FSharp.Wasm.Icons

/// The pictures of the menu, in the style of the icon library (a 24 by 24 grid, a stroke of 2): what the library has no icon for, the areas of a concentrator.  They are data like the icons of the
/// library, and are drawn by the same code (`IconScene.view`).
module Glyphs =

    let overview : Icon = icon "overview" [ Rect (3.0, 3.0, 7.0, 9.0, 1.0); Rect (14.0, 3.0, 7.0, 5.0, 1.0); Rect (14.0, 12.0, 7.0, 9.0, 1.0); Rect (3.0, 16.0, 7.0, 5.0, 1.0) ]

    /// A crusher: the jaws over the discharge.
    let crushing : Icon = icon "crushing" [ Polygon [ (3.0, 4.0); (21.0, 4.0); (16.0, 13.0); (8.0, 13.0) ]; Polyline [ (9.0, 13.0); (9.0, 20.0); (15.0, 20.0); (15.0, 13.0) ] ]

    /// A mill seen from its end: the shell, the charge, the trunnion.
    let milling : Icon = icon "milling" [ Circle (12.0, 12.0, 9.0); Circle (12.0, 12.0, 2.0); Polyline [ (6.0, 15.0); (9.0, 12.0); (12.0, 16.0); (15.0, 11.0); (18.0, 15.0) ] ]

    /// A flotation cell: the tank, the mechanism, the bubbles of the froth.
    let flotation : Icon = icon "flotation" [ Rect (4.0, 9.0, 16.0, 12.0, 2.0); Line (12.0, 3.0, 12.0, 13.0); Circle (8.0, 5.0, 1.5); Circle (16.0, 6.0, 1.0); Circle (14.0, 3.0, 0.5) ]

    /// A thickener: the tank with its cone and the rake.
    let thickening : Icon = icon "thickening" [ Polygon [ (3.0, 5.0); (21.0, 5.0); (21.0, 13.0); (14.0, 20.0); (10.0, 20.0); (3.0, 13.0) ]; Line (12.0, 5.0, 12.0, 15.0); Line (7.0, 14.0, 17.0, 14.0) ]

    /// Water, air and power: a bolt.
    let utilities : Icon = icon "utilities" [ Polygon [ (13.0, 2.0); (4.0, 14.0); (12.0, 14.0); (11.0, 22.0); (20.0, 10.0); (12.0, 10.0) ] ]

    let alarms : Icon = icon "alarms" [ Path "M6 8a6 6 0 0 1 12 0c0 7 3 9 3 9H3s3-2 3-9"; Path "M10.3 21a1.94 1.94 0 0 0 3.4 0" ]

    let trends : Icon = icon "trends" [ Polyline [ (3.0, 3.0); (3.0, 21.0); (21.0, 21.0) ]; Polyline [ (7.0, 15.0); (11.0, 10.0); (14.0, 13.0); (20.0, 6.0) ] ]

    /// The simulator: the sliders of a mixing desk.
    let simulator : Icon =
        icon "simulator" [ Line (4.0, 21.0, 4.0, 14.0); Line (4.0, 10.0, 4.0, 3.0); Line (12.0, 21.0, 12.0, 12.0); Line (12.0, 8.0, 12.0, 3.0); Line (20.0, 21.0, 20.0, 16.0); Line (20.0, 12.0, 20.0, 3.0)
                           Line (2.0, 14.0, 6.0, 14.0); Line (10.0, 8.0, 14.0, 8.0); Line (18.0, 16.0, 22.0, 16.0) ]
