namespace FSharp.Wasm.Scada.Mining.Hmi

open FSharp.Math
open FSharp.Gui
open FSharp.Wasm.Scada.Mining

/// What the operator has picked on a page of an area: a drive or a control loop, whose faceplate is open.
type Selection =
    | Drive of int
    | Loop of string

/// The pages of the control room: the id of a page is the id of its item in the menu.
module Pages =
    [<Literal>]
    let Overview = "overview"
    [<Literal>]
    let Alarms = "alarms"
    [<Literal>]
    let Trends = "trends"
    [<Literal>]
    let Simulator = "simulator"

    /// In the order of the menu: the overview, the areas in the order the ore flows through them, then what looks across all of them.
    let all : string list = [ Overview ] @ Areas.all @ [ Alarms; Trends; Simulator ]

    let isArea (page: string) : bool = List.contains page Areas.all

type Model =
    { Page: string
      Ui: UiState
      /// The plant is an object (its controller is one): a message that is a command changes it in place, and the model that comes back is a new value so that the host sees that something happened.
      Plant: Plant
      Selected: Selection option
      Collapsed: bool
      /// The group of instruments the trend page shows.
      Trend: string
      /// Where the pointer is over the trend chart.
      Pointer: Vec2 option
      /// The series of the trend chart that are switched off.
      Hidden: string list
      /// The area the alarm page lists; "" for all of them.
      Filter: string
      /// How many entries of the journal the alarm page has scrolled past.
      Scroll: float32
      /// Whether the drawer of the menu is open (a phone: the menu is not at the side).
      Drawer: bool
      /// How far the page itself is scrolled: a window lower than the page, a phone.
      PageScroll: float32 }

type Msg =
    | Go of string
    | Gui of UiMsg
    | Cmd of Command
    | Select of Selection
    | Collapse
    | Trend of string
    | Pointer of Vec2 option
    | Toggle of string
    | Filter of string
    | Scrolled of float32
    | Speed of float
    | Key of string
    | Drawer of bool
    | PageScrolled of float32

module Model =
    let init (plant: Plant) : Model =
        { Page = Pages.Overview; Ui = UiState.empty; Plant = plant; Selected = None; Collapsed = false
          Trend = "throughput"; Pointer = None; Hidden = []; Filter = ""; Scroll = 0.0f; Drawer = false; PageScroll = 0.0f }

    /// The keys of the control room: a digit opens the page of that place in the menu, Escape lets go of what is picked.
    let private key (k: string) (m: Model) : Model =
        match k with
        | "Escape" -> { m with Selected = None }
        | _ when k.Length = 1 && k.[0] >= '1' && k.[0] <= '9' ->
            let at = int k.[0] - int '1'
            (match List.tryItem at Pages.all with
             | Some page -> { m with Page = page; Selected = None; PageScroll = 0.0f }
             | None -> m)
        | _ -> m

    let update (m: Model) (msg: Msg) : Model =
        match msg with
        | Go page -> { m with Page = page; Selected = None; Pointer = None; PageScroll = 0.0f; Drawer = false }
        | Gui u -> { m with Ui = UiState.update m.Ui u }
        | Cmd c ->
            m.Plant.Do c
            { m with Plant = m.Plant }
        | Select s -> { m with Selected = Some s }
        | Collapse -> { m with Collapsed = not m.Collapsed }
        | Trend g -> { m with Trend = g; Pointer = None }
        | Pointer p -> { m with Pointer = p }
        | Toggle name -> { m with Hidden = (if List.contains name m.Hidden then List.filter ((<>) name) m.Hidden else name :: m.Hidden) }
        | Filter area -> { m with Filter = area; Scroll = 0.0f }
        | Scrolled y -> { m with Scroll = y }
        | Speed v ->
            m.Plant.Speed <- v
            { m with Plant = m.Plant }
        | Key k -> key k m
        | Drawer o -> { m with Drawer = o }
        | PageScrolled y -> { m with PageScroll = y }
