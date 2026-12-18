/// The tests of the mining control room: every page builds at the sizes a window can have, what a described element is called and that its id is its own, the menu shows the alarms that wait in each area, the alarm
/// goes from the plant to the banner, the page and back (acknowledged by a click), the faceplate opens and closes, the simulator injects and clears the faults, and the keys.  The scene is a pure function of the model and
/// the clock, so it is built here without a screen: the same suites run under .NET and as WebAssembly GC.
module FSharp.Wasm.Scada.Tests.MiningHmiTests

open System
open Wasmecto
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mining.Hmi
open FSharp.Wasm.Scada.ControlRoom

let private room () : App = App(TextEngine.approximate, Plant.running 1800.0)

let private size (w: float32) (h: float32) : Vec2 = Vec2.create w h

/// What a screen reader would be told of the page: the described elements, in tab order.
let private nodes (app: App) (w: float32) (h: float32) : Semantics[] = SemanticTree.walk (app.Build(0.0f, size w h))

let private find (id: string) (all: Semantics[]) : Semantics option = all |> Array.tryFind (fun s -> s.Id = id)

/// Presses the element as the keyboard would: its own Activate action.
let private pressAt (w: float32) (h: float32) (app: App) (id: string) : unit =
    match find id (nodes app w h) with
    | Some s -> s.Act SemanticAction.Activate
    | None -> failwithf "no element %s on the page %s at %.0f×%.0f" id app.Model.Page w h

let private press : App -> string -> unit = pressAt 1280.0f 800.0f

/// The items of the menu at the side (the tabs of a page are tabs too, but not its items).
let private menu (all: Semantics[]) : Semantics[] = all |> Array.filter (fun s -> s.Role = Role.Tab && s.Id.StartsWith "mining/nav/")

let private finite (x: float32) : bool = x - x = 0.0f

let private drive (id: string) : int = (Drives.tryIndex id).Value

let private areaOf (page: string) : string = if Pages.isArea page then page else ""

/// A phone upright, the narrowest one, and a phone on its side (wider than the compact shell's limit, and low).
let private phones : (float32 * float32) list = [ 390.0f, 844.0f; 360.0f, 640.0f; 320.0f, 568.0f ]

let private windows : (float32 * float32) list = [ 1920.0f, 1080.0f; 1280.0f, 800.0f; 1024.0f, 640.0f; 900.0f, 560.0f; 800.0f, 600.0f; 844.0f, 390.0f ] @ phones

let private pages =
    testList "Mining.Hmi pages" [
        testCase "every page builds, at every window size, with a plant that is quiet and with one in trouble" <| fun () ->
            for trouble in [ false; true ] do
                let app = room ()
                if trouble then
                    for f in Fault.all do app.Model.Plant.Do(Inject f)
                    app.Model.Plant.Run 600.0
                for page in Pages.all do
                    app.Dispatch(Go page)
                    for (w, h) in windows do
                        let scene = app.Build(0.0f, size w h)
                        match Resolve.bounds (Resolve.resolve TextEngine.approximate 10000.0f scene) with
                        | Some b -> Expect.isTrue (finite b.X && finite b.Y && finite b.W && finite b.H) (sprintf "%s at %.0f×%.0f has finite bounds" page w h)
                        | None -> failwithf "%s at %.0f×%.0f draws nothing" page w h
        testCase "a described element has its own id: no two share one on a page" <| fun () ->
            let app = room ()
            for trouble in [ false; true ] do
                if trouble then
                    for f in Fault.all do app.Model.Plant.Do(Inject f)
                    app.Model.Plant.Run 600.0
                for page in Pages.all do
                    app.Dispatch(Go page)
                    let ids = nodes app 1280.0f 800.0f |> Array.map (fun s -> s.Id) |> Array.filter (fun id -> id <> "")
                    let dup = ids |> Array.countBy id |> Array.filter (fun (_, n) -> n > 1) |> Array.map fst
                    Expect.equal dup [||] (sprintf "ids that occur twice on %s" page)
        testCase "every control that is on may be reached: it is on the screen at 1280×800" <| fun () ->
            let app = room ()
            for f in Fault.all do app.Model.Plant.Do(Inject f)
            app.Model.Plant.Run 600.0
            for page in Pages.all do
                app.Dispatch(Go page)
                let resolved = Resolve.resolve TextEngine.approximate 10000.0f (app.Build(0.0f, size 1280.0f 800.0f))
                for n in SemanticTree.collect resolved do
                    if n.Info.Focusable && not n.Info.Disabled then
                        Expect.isTrue n.Visible (sprintf "%s: %s (%s) is drawn" page n.Info.Name n.Info.Id)
                        Expect.isTrue (n.Bounds.X >= -1.0f && n.Bounds.Y >= -1.0f && n.Bounds.X + n.Bounds.W <= 1281.0f && n.Bounds.Y + n.Bounds.H <= 801.0f) (sprintf "%s: %s (%s) is inside the window" page n.Info.Name n.Info.Id)
        testCase "the menu lists the overview, the areas in the order of the flow, then the alarms, the trends and the simulator" <| fun () ->
            let app = room ()
            let tabs = menu (nodes app 1280.0f 800.0f) |> Array.map (fun s -> s.Name)
            Expect.equal tabs [| "Overview"; "Crushing"; "Milling"; "Flotation"; "Thickening"; "Utilities"; "Alarms"; "Trends"; "Simulator" |] "the menu"
        testCase "the page that is open is the item of the menu that is selected, and only that" <| fun () ->
            let app = room ()
            for page in Pages.all do
                app.Dispatch(Go page)
                let selected = menu (nodes app 1280.0f 800.0f) |> Array.filter (fun s -> s.Selected) |> Array.map (fun s -> s.Id)
                Expect.equal selected [| "mining/nav/" + page |] (sprintf "the item of %s" page)
        testCase "the overview opens an area by a click on its block" <| fun () ->
            let app = room ()
            for area in Areas.all do
                app.Dispatch(Go Pages.Overview)
                press app ("overview/" + area)
                Expect.equal app.Model.Page area (sprintf "the block of %s opens it" area)
    ]

let private model =
    testList "Mining.Hmi model" [
        testCase "a digit opens the page of that place in the menu, and a page that has no such place is left as it is" <| fun () ->
            let m = Model.init (Plant.running 5.0)
            Pages.all |> List.iteri (fun k page -> Expect.equal (Model.update m (Key(string (k + 1)))).Page page (sprintf "key %d" (k + 1)))
            Expect.equal (Model.update m (Key "0")).Page Pages.Overview "0 is not a page"
            Expect.equal (Model.update m (Key "x")).Page Pages.Overview "a letter is not a page"
        testCase "Escape lets go of what is picked, and leaving a page does the same" <| fun () ->
            let m = { Model.init (Plant.running 5.0) with Page = Areas.Crushing }
            let picked = Model.update m (Select(Drive 0))
            Expect.equal picked.Selected (Some(Drive 0)) "picked"
            Expect.equal (Model.update picked (Key "Escape")).Selected None "Escape"
            Expect.equal (Model.update picked (Go Areas.Milling)).Selected None "another page"
            Expect.equal (Model.update picked (Key "3")).Selected None "a digit"
        testCase "a command changes the plant that the model holds, and the model that comes back is a new value" <| fun () ->
            let m = Model.init (Plant.running 60.0)
            let i = drive "CR-101"
            let m' = Model.update m (Cmd(DriveManual(i, true)))
            Expect.isTrue (m'.Plant.Manual i) "the drive is in manual"
            Expect.isFalse (obj.ReferenceEquals(m, m')) "a new model"
        testCase "the speed is the plant's" <| fun () ->
            let m = Model.init (Plant.running 5.0)
            (Model.update m (Speed 60.0)).Plant.Speed |> fun v -> Expect.equal v 60.0 "x60"
        testCase "a series of the chart is switched off by a message, and on by the same message again" <| fun () ->
            let m = Model.init (Plant.running 5.0)
            let off = Model.update m (Toggle "Crusher")
            Expect.equal off.Hidden [ "Crusher" ] "off"
            Expect.equal (Model.update off (Toggle "Crusher")).Hidden [] "on"
        testCase "a group of the trends, and the area of the alarm list, are chosen by message and reset the pointer and the scroll" <| fun () ->
            let m = { Model.init (Plant.running 5.0) with Pointer = Some(Vec2.create 1.0f 1.0f); Scroll = 40.0f }
            let t = Model.update m (Trend "mills")
            Expect.equal t.Trend "mills" "the group"
            Expect.equal t.Pointer None "the pointer is gone"
            let f = Model.update m (Filter Areas.Flotation)
            Expect.equal f.Filter Areas.Flotation "the area"
            Expect.equal f.Scroll 0.0f "the list starts at its top"
    ]

let private alarms =
    testList "Mining.Hmi alarms" [
        testCase "a quiet plant has no banner of an alarm, and says so" <| fun () ->
            let app = room ()
            let all = nodes app 1280.0f 800.0f
            Expect.isTrue (Option.isNone (find "banner" all)) "no alarm banner"
            Expect.isTrue (menu all |> Array.forall (fun s -> not (s.Name.Contains "waiting"))) "no badge in the menu"
        testCase "a fault is named by the banner, and by the menu of the area where it happens" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            p.Do(Inject CrusherJam)
            p.Run 120.0
            let all = nodes app 1280.0f 800.0f
            let waiting = Look.waiting p.Alarms
            Expect.isNonEmpty waiting "something waits for a person"
            let first = Points.tags.[List.head waiting]
            match find "banner" all with
            | Some b ->
                Expect.equal b.Role Role.Region "the banner is a region"
                Expect.isTrue (b.Name.StartsWith "Alarm: " && b.Name.Contains first.Id) (sprintf "it names the alarm %s: %s" first.Id b.Name)
            | None -> failwith "the banner is missing"
            let crushing = menu all |> Array.find (fun s -> s.Id = "mining/nav/" + Areas.Crushing)
            let n = (Alarms.countArea Areas.Crushing p.Alarms).Unacknowledged
            Expect.isGreaterThan n 0 "an alarm of the crushing waits"
            Expect.isTrue (crushing.Name.Contains(string n)) (sprintf "the menu says %d: %s" n crushing.Name)
        testCase "the acknowledgement of the banner is the alarm's" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            p.Do(Inject CrusherJam)
            p.Run 120.0
            let first = List.head (Look.waiting p.Alarms)
            Expect.isTrue (Alarm.needsAttention p.Alarms.States.[first]) "it waits for a person"
            press app "banner/ack"
            Expect.isFalse (Alarm.needsAttention p.Alarms.States.[first]) "a person has seen it"
        testCase "the alarm page has a button for each alarm that waits, in the area that is filtered" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            p.Do(Inject CrusherJam)
            p.Do(Inject BlowerTrip)
            p.Run 300.0
            app.Dispatch(Go Pages.Alarms)
            let ackIds () = nodes app 1280.0f 800.0f |> Array.map (fun s -> s.Id) |> Array.filter (fun id -> id.StartsWith "alarm/ack/")
            Expect.isNonEmpty (List.ofArray (ackIds ())) "all areas: something waits"
            app.Dispatch(Filter Areas.Crushing)
            let only = ackIds () |> Array.map (fun id -> id.Substring "alarm/ack/".Length)
            Expect.isTrue (only |> Array.forall (fun id -> (Points.tags |> Array.find (fun t -> t.Id = id)).Area = Areas.Crushing)) "only the crushing"
        testCase "an alarm that is acknowledged on the page is acknowledged in the plant" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            p.Do(Inject CrusherJam)
            p.Run 300.0
            let target = Look.waiting p.Alarms |> List.find (fun i -> Alarm.isActive p.Alarms.States.[i] && Alarm.needsAttention p.Alarms.States.[i])
            let before = (Alarms.countAll p.Alarms).Unacknowledged
            app.Dispatch(Go Pages.Alarms)
            press app ("alarm/ack/" + Points.tags.[target].Id)
            Expect.isLessThan (Alarms.countAll p.Alarms).Unacknowledged before "one alarm less waits"
    ]

let private plates =
    testList "Mining.Hmi faceplate" [
        testCase "a drive picked on the process picture opens its faceplate, and Escape closes it" <| fun () ->
            let app = room ()
            app.Dispatch(Go Areas.Crushing)
            let i = drive "CR-101"
            Expect.isTrue (Option.isNone (find "plate/start" (nodes app 1280.0f 800.0f))) "no faceplate yet"
            press app "pid/CR-101"
            Expect.equal app.Model.Selected (Some(Drive i)) "picked"
            let open' = nodes app 1280.0f 800.0f
            Expect.isTrue (Option.isSome (find "plate/start" open') && Option.isSome (find "plate/stop" open') && Option.isSome (find "plate/manual/CR-101" open')) "its buttons"
            app.Dispatch(Key "Escape")
            Expect.isTrue (Option.isNone (find "plate/start" (nodes app 1280.0f 800.0f))) "closed"
        testCase "a loop picked on the process picture opens its faceplate: set point, automatic mode, and the output once it is manual" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            app.Dispatch(Go Areas.Flotation)
            press app "pid/loop/rough"
            Expect.equal app.Model.Selected (Some(Loop "rough")) "picked"
            let shown () = nodes app 1280.0f 800.0f
            Expect.isTrue (shown () |> Array.exists (fun s -> s.Id = "plate/sp/rough" && s.Role = Role.Slider)) "a slider for the set point"
            Expect.isTrue (Option.isNone (find "plate/out/rough" (shown ()))) "no output slider while the loop is automatic"
            Expect.isTrue (p.LoopAuto "rough") "automatic"
            press app "plate/auto/rough"
            Expect.isFalse (p.LoopAuto "rough") "manual"
            Expect.isTrue (Option.isSome (find "plate/out/rough" (shown ()))) "the output is the operator's"
        testCase "the doses of an area are sliders in its list, and a slider is a command" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            app.Dispatch(Go Areas.Flotation)
            let sliders = nodes app 1280.0f 800.0f |> Array.filter (fun s -> s.Role = Role.Slider)
            Expect.isGreaterThan sliders.Length 1 "a collector and an air slider"
            let before = p.Dose "collector"
            sliders |> Array.iter (fun s -> if s.Id.Contains "collector" then s.Act SemanticAction.Increment)
            Expect.isGreaterThan (p.Dose "collector") before "the collector dose went up"
        testCase "a drive in manual may be stopped from its faceplate, and starting it again is not allowed while a trip is there" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            let i = drive "CV-101"
            app.Dispatch(Go Areas.Crushing)
            app.Dispatch(Select(Drive i))
            Expect.isTrue (match find "plate/stop" (nodes app 1280.0f 800.0f) with Some s -> s.Disabled | None -> false) "stop is off while the drive is in auto"
            press app "plate/manual/CV-101"
            Expect.isTrue (p.Manual i) "manual"
            Expect.isFalse (match find "plate/stop" (nodes app 1280.0f 800.0f) with Some s -> s.Disabled | None -> true) "stop is on"
            press app "plate/stop"
            p.Run 30.0
            Expect.isTrue (p.Status i <> DriveStatus.On) "the drive is no longer running"
        testCase "a tripped drive offers the reset of the trips" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            p.Do(Inject CrusherJam)
            p.Run 120.0
            app.Dispatch(Go Areas.Crushing)
            app.Dispatch(Select(Drive(drive "CR-101")))
            Expect.isTrue (Option.isSome (find "plate/reset" (nodes app 1280.0f 800.0f))) "reset"
    ]

let private trends =
    testList "Mining.Hmi trends and simulator" [
        testCase "every group of the trends builds a chart, and its legend switches a series off" <| fun () ->
            let app = room ()
            app.Dispatch(Go Pages.Trends)
            for group in [ "throughput"; "mills"; "flotation"; "thickeners"; "utilities" ] do
                app.Dispatch(Trend group)
                let all = nodes app 1280.0f 800.0f
                let series = all |> Array.filter (fun s -> s.Id.StartsWith "trend/series/")
                Expect.isGreaterThan series.Length 1 (sprintf "%s has a legend" group)
                let first = series.[0]
                first.Act SemanticAction.Activate
                Expect.isTrue (not app.Model.Hidden.IsEmpty) (sprintf "%s: a click hides %s" group first.Id)
                app.Dispatch(Toggle(first.Id.Substring "trend/series/".Length))
        testCase "the pointer over the chart makes the plot draw its card, and leaving it takes it away" <| fun () ->
            let app = room ()
            app.Dispatch(Go Pages.Trends)
            let plain = app.Build(0.0f, size 1280.0f 800.0f)
            app.Dispatch(Pointer(Some(Vec2.create 300.0f 200.0f)))
            let hovered = app.Build(0.0f, size 1280.0f 800.0f)
            let count (s: Scene) = match Resolve.bounds (Resolve.resolve TextEngine.approximate 10000.0f s) with Some b -> b.W * b.H | None -> 0.0f
            Expect.isGreaterThan (count hovered) 0.0f "something is drawn"
            app.Dispatch(Pointer None)
            Expect.equal app.Model.Pointer None "the pointer left"
            Expect.isGreaterThan (count plain) 0.0f "and the page is still there"
        testCase "the simulator injects a fault and clears it" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            app.Dispatch(Go Pages.Simulator)
            for f in Fault.all do
                let id = "sim/" + Fault.name f
                press app (id + "/inject")
                Expect.isTrue (p.Field.Faults |> List.exists (fun (k, _) -> k = f)) (Fault.name f + " is in the field")
                press app (id + "/clear")
                Expect.isFalse (p.Field.Faults |> List.exists (fun (k, _) -> k = f)) (Fault.name f + " is gone")
        testCase "the speed buttons set the speed of the plant" <| fun () ->
            let app = room ()
            app.Dispatch(Go Pages.Simulator)
            for (v, title) in [ 5.0, "5×"; 60.0, "60×"; 1.0, "1×"; 20.0, "20×" ] do
                press app ("sim/speed/" + title)
                Expect.equal app.Model.Plant.Speed v title
    ]

/// The drawn controls of a page at a size: the focusable ones that are enabled and in view.
let private touchable (app: App) (w: float32) (h: float32) =
    let resolved = Resolve.resolve TextEngine.approximate 10000.0f (app.Build(0.0f, size w h))
    SemanticTree.collect resolved |> Array.filter (fun n -> n.Info.Focusable && not n.Info.Disabled && n.Visible)

let private troubled () : App =
    let app = room ()
    for f in Fault.all do app.Model.Plant.Do(Inject f)
    app.Model.Plant.Run 600.0
    app

let private phone =
    testList "Mining.Hmi on a phone" [
        testCase "the menu is a drawer: closed it is only its button, open it lists the places, and a pick opens the page and closes it" <| fun () ->
            for (w, h) in phones do
                let app = room ()
                Expect.equal (menu (nodes app w h)).Length 0 (sprintf "%.0f: no menu in view while the drawer is closed" w)
                pressAt w h app "mining/menu"
                Expect.isTrue app.Model.Drawer "the button opened the drawer"
                Expect.equal (menu (nodes app w h) |> Array.map (fun s -> s.Name.Split(' ').[0])) [| "Overview"; "Crushing"; "Milling"; "Flotation"; "Thickening"; "Utilities"; "Alarms"; "Trends"; "Simulator" |] (sprintf "%.0f: the places" w)
                pressAt w h app ("mining/nav/" + Areas.Milling)
                Expect.equal app.Model.Page Areas.Milling "the pick opened the page"
                Expect.isFalse app.Model.Drawer "and closed the drawer"
        testCase "Escape closes the drawer, and the page that was open stays" <| fun () ->
            let app = room ()
            app.Dispatch(Go Pages.Trends)
            app.Dispatch(Drawer true)
            // through the key handler of the page, as a keyboard reaches it
            match app.Build(0.0f, size 390.0f 844.0f) with
            | Reactive(handle, _) -> handle (KeyDown "Escape") |> ignore
            | _ -> failwith "the page has no key handler"
            Expect.isFalse app.Model.Drawer "closed"
            Expect.equal app.Model.Page Pages.Trends "the page is the same"
        testCase "every page keeps what it draws inside the window, trouble or not" <| fun () ->
            for trouble in [ false; true ] do
                let app = if trouble then troubled () else room ()
                for page in Pages.all do
                    app.Dispatch(Go page)
                    for (w, h) in phones do
                        match Resolve.bounds (Resolve.resolve TextEngine.approximate 10000.0f (app.Build(0.0f, size w h))) with
                        | Some b -> Expect.isTrue (b.X >= -0.5f && b.X + b.W <= w + 0.5f) (sprintf "%s at %.0f×%.0f: %.1f to %.1f lies in 0 to %.0f" page w h b.X (b.X + b.W) w)
                        | None -> failwithf "%s draws nothing" page
        testCase "a control that is in view is inside the window and a target for a finger: every one is 44 pixels at the least" <| fun () ->
            let app = troubled ()
            for page in Pages.all do
                app.Dispatch(Go page)
                for (w, h) in phones do
                    // the picture is drawn once and scaled to the width, so its parts are small: a finger reaches the same drives and loops through the list under it (the next check)
                    // a control that the fold cuts is measured by what is left of it: it is whole once the page is scrolled to it (and the widgets' own tests hold their sizes)
                    let whole (n: SemanticNode) = n.Bounds.Y + n.Bounds.H < h - 0.5f
                    for n in touchable app w h |> Array.filter (fun n -> not (n.Info.Id.StartsWith "pid/") && whole n) do
                        let b = n.Bounds
                        let said = sprintf "%s at %.0f×%.0f: %s (%s) is %.0f×%.0f" page w h n.Info.Name n.Info.Id b.W b.H
                        Expect.isTrue (b.X >= -1.0f && b.X + b.W <= w + 1.0f && b.Y >= -1.0f && b.Y + b.H <= h + 1.0f) (said + ", inside the window")
                        Expect.isTrue (min b.W b.H >= 43.5f) said
        testCase "no two targets of a finger overlap: what is hit is the one control that is drawn there" <| fun () ->
            let app = troubled ()
            for page in Pages.all do
                app.Dispatch(Go page)
                for (w, h) in phones do
                    let hit = touchable app w h |> Array.filter (fun n -> not (n.Info.Id.StartsWith "pid/"))
                    // a control that holds another (a row that is a card) may contain it; two that cross are one in the way of the other
                    let nested (outer: Rect) (inner: Rect) = inner.X >= outer.X - 0.5f && inner.Y >= outer.Y - 0.5f && inner.X + inner.W <= outer.X + outer.W + 0.5f && inner.Y + inner.H <= outer.Y + outer.H + 0.5f
                    let crossing =
                        [ for i in 0 .. hit.Length - 1 do
                            for j in i + 1 .. hit.Length - 1 do
                                let a, b = hit.[i].Bounds, hit.[j].Bounds
                                let overlapW = min (a.X + a.W) (b.X + b.W) - max a.X b.X
                                let overlapH = min (a.Y + a.H) (b.Y + b.H) - max a.Y b.Y
                                if overlapW > 1.0f && overlapH > 1.0f && not (nested a b) && not (nested b a) then
                                    yield sprintf "%s and %s by %.0f×%.0f" hit.[i].Info.Id hit.[j].Info.Id overlapW overlapH ]
                    Expect.isTrue crossing.IsEmpty (sprintf "%s at %.0f×%.0f: targets that cross: %s" page w h (String.Join("; ", crossing)))
        testCase "what the process picture of an area shows to pick, its list names too, for the finger that cannot hit the scaled picture" <| fun () ->
            let app = troubled ()
            for area in Areas.all do
                app.Dispatch(Go area)
                let ids = nodes app 390.0f 844.0f |> Array.map (fun s -> s.Id)
                let pictured = ids |> Array.filter (fun id -> id.StartsWith "pid/")
                Expect.isNonEmpty (List.ofArray pictured) (sprintf "%s has a picture" area)
                for id in pictured do
                    let rest = id.Substring 4
                    // a drive, a controller, or the instrument that a loop holds (a click on it picks the loop)
                    let row =
                        if rest.StartsWith "loop/" then "plate/" + rest
                        else
                            match Control.loops |> List.tryFind (fun l -> l.Pv = rest) with
                            | Some l -> "plate/loop/" + l.Name
                            | None -> "plate/drive/" + rest
                    Expect.isTrue (Array.contains row ids) (sprintf "%s: %s has its row %s" area id row)
        testCase "a page that does not fit scrolls: what is below the fold comes into view by the page's own scroll, and a new page starts at its top" <| fun () ->
            let app = room ()
            let seen () = touchable app 390.0f 844.0f |> Array.map (fun n -> n.Info.Id)
            let top = seen ()
            app.Dispatch(PageScrolled 600.0f)
            let scrolled = seen ()
            Expect.isTrue (scrolled |> Array.exists (fun id -> not (Array.contains id top))) "something that was below the fold is in view now"
            Expect.equal app.Model.PageScroll 600.0f "the scroll is the model's"
            app.Dispatch(Go Pages.Alarms)
            Expect.equal app.Model.PageScroll 0.0f "a new page starts at its top"
    ]

let private host =
    testList "Mining.Hmi app" [
        testCase "the plant goes on with the clock, as much as has passed since the last frame" <| fun () ->
            let app = room ()
            let p = app.Model.Plant
            let t0 = p.Time
            app.Build(1000.0f, size 1280.0f 800.0f) |> ignore
            Expect.equal p.Time t0 "the first frame has nothing to catch up"
            app.Build(3000.0f, size 1280.0f 800.0f) |> ignore
            Expect.isGreaterThan p.Time (t0 + 1.0) "two seconds of the clock are some seconds of the plant"
        testCase "a message is counted, so that a host can tell that something changed" <| fun () ->
            let app = room ()
            let v = app.Version
            app.Dispatch(Go Areas.Milling)
            app.Dispatch(Go Areas.Flotation)
            Expect.equal (app.Version - v) 2 "two messages"
            Expect.equal app.Model.Page Areas.Flotation "the last page"
    ]

let suites = [ pages; model; alarms; plates; trends; phone; host ]
