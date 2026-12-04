module FSharp.Wasm.Scada.Hmi.Page

// What the pages of the control-room demos have in common: the elements of the page by their id, and the 2D context of a canvas, each looked up once.  A lookup is a handle of the
// runtime, and a page that asks for its canvas in every frame leaves two handles behind in every frame: the element and its context.

open System.Collections.Generic
open Browser.Dom
open Browser.Canvas

let private elements = Dictionary<string, Element>()
let private contexts = Dictionary<string, Context2D>()

/// The element of the page with this id (the page is static: what is found once stays the element).
let el (id: string) : Element =
    match elements.TryGetValue id with
    | true, e -> e
    | _ ->
        let e = Element.ofId id
        elements.[id] <- e
        e

/// The 2D context of the canvas with this id.
let canvas (id: string) : Context2D =
    match contexts.TryGetValue id with
    | true, c -> c
    | _ ->
        let c = getContext (el id)
        contexts.[id] <- c
        c

/// Text for HTML: what a name or a message may contain, so that it is shown and not read as markup.
let esc (s: string) : string = s.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;").Replace("\"", "&quot;")
