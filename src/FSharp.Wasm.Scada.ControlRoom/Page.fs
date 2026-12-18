namespace FSharp.Wasm.Scada.ControlRoom

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui

/// What a page of a control room needs to be read on a phone: when to put its parts in one column, and a page that scrolls when the window is lower than the page.
module Page =

    /// The gap at the edge of a page and between its parts on a narrow window.
    let pad : float32 = 12.0f

    /// A page narrower than the compact shell's limit is a phone held upright: its parts go one under the other.
    let isNarrow (width: float32) : bool = width < Shell.compactBelow

    /// The parts of a column one under the other, `gap` apart and `pad` from the edges: the height that they need, and the scene.
    let stack (gap: float32) (parts: (float32 * Scene) list) : float32 * Scene =
        let height = parts |> List.sumBy fst |> (+) (gap * float32 (max 0 (parts.Length - 1)) + 2.0f * pad)
        height, shift pad pad (Look.column gap parts)

    /// A choice among `items` (a key and a title) as buttons that wrap to `width`, the chosen one the primary: the height and the scene.  What a strip of tabs is on a wide page.
    let chips (ui: Ui<'m>) (id: string) (items: (string * string) list) (selected: string) (onSelect: string -> unit) (width: float32) : float32 * Scene =
        let h = ui.Theme.ControlHeight
        // the target of a button is taller than the button on a touch screen: rows are as far apart as the targets are not to touch
        let gap = max 8.0f (ui.Theme.Target - h)
        let place (x: float32, y: float32, acc: Scene list) (key: string, title: string) =
            let w = Look.buttonWidth ui title
            let (x', y') = if x > 0.0f && x + w > width then (0.0f, y + h + gap) else (x, y)
            let button = Look.button ui (id + "/" + key) title (if key = selected then Button.Primary else Button.Secondary) true (fun () -> onSelect key)
            (x' + w + 8.0f, y', shift x' y' button :: acc)
        let (_, y, scenes) = items |> List.fold place (0.0f, 0.0f, [])
        y + h, Group (List.rev scenes)

    /// The page that `build` makes for a height of `minHeight` at least.  In a window that is lower the page scrolls (the wheel, a drag, the keys); in one that is high enough `build` gets the height it is given and nothing is added.
    let scrolled (ui: Ui<'m>) (id: string) (offset: float32) (onScroll: float32 -> unit) (width: float32) (height: float32) (minHeight: float32) (build: float32 -> Scene) : Scene =
        if height >= minHeight then build height
        else
            // the transparent rectangle gives the content its size and its origin: a scroll region measures what is drawn, and a page starts a pad away from its corner
            let content = Group [ rectangle { bounds 0.0f 0.0f width minHeight; fill Color.Transparent }; build minHeight ]
            ScrollView.viewNamed ui id "Page" { Width = width; Height = height; Offset = offset; OnScroll = onScroll } content

    /// A page that is a column of its own height (the column of a phone): it scrolls when the window is lower than it is, and is drawn as it is when it is not.
    let scrolledColumn (ui: Ui<'m>) (id: string) (offset: float32) (onScroll: float32 -> unit) (width: float32) (height: float32) (page: float32 * Scene) : Scene =
        let (needed, scene) = page
        scrolled ui id offset onScroll width height needed (fun _ -> scene)

    /// The page as the window wants it: the column that `narrow` makes on a phone, otherwise the layout of `wide` for a height of `minHeight` at least.
    let responsive (ui: Ui<'m>) (id: string) (offset: float32) (onScroll: float32 -> unit) (width: float32) (height: float32) (minHeight: float32) (wide: float32 -> Scene) (narrow: unit -> float32 * Scene) : Scene =
        if isNarrow width then scrolledColumn ui id offset onScroll width height (narrow ())
        else scrolled ui id offset onScroll width height minHeight wide
