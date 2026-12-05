namespace FSharp.Wasm.Telemetry

/// One line of the alarm journal: when it happened, to which tag, what happened and at what value.
type Entry = { Time: float; Tag: string; Kind: EventKind; Level: Level; Value: float }

/// What a screen shows about a set of alarms (a priority, an area, everything): how many are active, how many are waiting for a person, and the most important of the active ones.
type Counts = { Active: int; Unacknowledged: int; Worst: Priority option }

/// The alarm system of a plant: the tag database, the state of the alarm of every tag, and the journal.  It is a value: a step gives the next one, so a run can be replayed and tested.
type Alarms =
    { Tags: Tag[]
      States: State[]
      /// The newest first; the last `Alarms.journalLimit` entries.
      Journal: Entry list }

module Alarms =
    /// How many entries of the journal are kept.
    let journalLimit : int = 400

    let create (tags: Tag[]) : Alarms =
        { Tags = tags; States = Array.create tags.Length Alarm.initial; Journal = [] }

    let tryFind (id: string) (a: Alarms) : int option = a.Tags |> Array.tryFindIndex (fun t -> t.Id = id)

    /// The readings of one moment (`values` in the order of the tags, `qualities` the same, a missing one is good) go through the alarm of every tag.
    let step (time: float) (values: float[]) (qualities: Quality[]) (a: Alarms) : Alarms =
        let states = Array.copy a.States
        let mutable journal = a.Journal
        for i in 0 .. a.Tags.Length - 1 do
            let quality = if i < qualities.Length then qualities.[i] else Good
            let (s, events) = Alarm.step a.Tags.[i].Limits states.[i] { Time = time; Value = values.[i]; Quality = quality }
            states.[i] <- s
            for e in events do
                journal <- { Time = e.Time; Tag = a.Tags.[i].Id; Kind = e.Kind; Level = e.Level; Value = e.Value } :: journal
        { a with States = states; Journal = List.truncate journalLimit journal }

    /// A person acknowledges the alarms of the tags the predicate picks (all of them: `fun _ -> true`; one area: `fun t -> t.Area = "Milling"`).
    let acknowledgeWhere (time: float) (pick: Tag -> bool) (a: Alarms) : Alarms =
        let states = Array.copy a.States
        let mutable journal = a.Journal
        for i in 0 .. a.Tags.Length - 1 do
            if pick a.Tags.[i] then
                let (s, events) = Alarm.acknowledge time states.[i]
                states.[i] <- s
                for e in events do
                    journal <- { Time = e.Time; Tag = a.Tags.[i].Id; Kind = e.Kind; Level = e.Level; Value = e.Value } :: journal
        { a with States = states; Journal = List.truncate journalLimit journal }

    let acknowledge (time: float) (id: string) (a: Alarms) : Alarms = acknowledgeWhere time (fun t -> t.Id = id) a

    let acknowledgeAll (time: float) (a: Alarms) : Alarms = acknowledgeWhere time (fun _ -> true) a

    let private mapState (id: string) (f: State -> State) (a: Alarms) : Alarms =
        match tryFind id a with
        | Some i ->
            let states = Array.copy a.States
            states.[i] <- f states.[i]
            { a with States = states }
        | None -> a

    /// Keep the alarm of a tag from telling anyone (it is being worked on); its state goes on being kept.
    let shelve (id: string) (a: Alarms) : Alarms = mapState id Alarm.shelve a

    let unshelve (id: string) (a: Alarms) : Alarms = mapState id Alarm.unshelve a

    /// The tags whose alarm is shelved.
    let shelved (a: Alarms) : int list = [ for i in 0 .. a.Tags.Length - 1 do if a.States.[i].Shelved then yield i ]

    /// The alarm summary: the tags whose alarm is active or waits for a person, a shelved one left out.  The ones that need a person come first, then the more important, then the newer.
    let summary (a: Alarms) : int list =
        [ for i in 0 .. a.Tags.Length - 1 do
            let s = a.States.[i]
            if not s.Shelved && (Alarm.isActive s || Alarm.needsAttention s) then yield i ]
        |> List.sortBy (fun i ->
            let s = a.States.[i]
            ((if Alarm.needsAttention s then 0 else 1), -(Priority.rank a.Tags.[i].Priority), -s.Since))

    /// How many alarms of the tags the predicate picks are active and how many wait for a person, and the most important priority among the active ones.
    let count (pick: Tag -> bool) (a: Alarms) : Counts =
        let mine = summary a |> List.filter (fun i -> pick a.Tags.[i])
        let active = mine |> List.filter (fun i -> Alarm.isActive a.States.[i])
        { Active = active.Length
          Unacknowledged = mine |> List.filter (fun i -> Alarm.needsAttention a.States.[i]) |> List.length
          Worst =
            match active with
            | [] -> None
            | _ -> active |> List.map (fun i -> a.Tags.[i].Priority) |> List.maxBy Priority.rank |> Some }

    let countArea (area: string) (a: Alarms) : Counts = count (fun t -> t.Area = area) a

    let countPriority (p: Priority) (a: Alarms) : Counts = count (fun t -> t.Priority = p) a

    let countAll (a: Alarms) : Counts = count (fun _ -> true) a
