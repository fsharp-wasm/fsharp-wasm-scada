namespace FSharp.Wasm.Telemetry

open FSharp.Wasm.Persist

/// One line of the alarm journal: when it happened, to which tag, what happened and at what value.
type Entry = { Time: float; Tag: string; Kind: EventKind; Level: Level; Value: float }

/// What a screen shows about a set of alarms (a priority, an area, everything): how many are active, how many are waiting for a person, and the most important of the active ones.
type Counts = { Active: int; Unacknowledged: int; Worst: Priority option }

/// How many entries of the journal a screen lists.
module AlarmLimits =
    [<Literal>]
    let Listed = 400

/// The alarm system of a plant: the tag database, the state of the alarm of every tag, and the journal.  It is a value: a step gives the next one, so a run can be replayed and tested.  The journal is
/// an event journal of the platform (`Persist.Journal`): a version a reader holds is frozen while the plant goes on, and every entry is on the chain of its tag (the index of the tag in `Tags`), so that
/// the history of one tag follows its own entries (`Alarms.history`) and never scans the journal of the plant.
type Alarms =
    { Tags: Tag[]
      States: State[]
      Log: Journal<Entry> }
    /// The newest first; the last `Alarms.journalLimit` entries: what a screen lists.
    member a.Journal : Entry list =
        let n = Journal.count a.Log
        Journal.since (max 0 (n - AlarmLimits.Listed)) a.Log |> Array.rev |> List.ofArray

module Alarms =
    /// How many entries of the journal are listed.
    let journalLimit : int = AlarmLimits.Listed

    /// How many entries are kept for the history of a tag.  When the journal holds twice as many it is rebuilt from the newest ones, so that a plant that runs for weeks does not grow it for ever.
    let retention : int = 4000

    let private entry (tag: Tag) (e: Event) : Entry = { Time = e.Time; Tag = tag.Id; Kind = e.Kind; Level = e.Level; Value = e.Value }

    let private compact (tags: Tag[]) (log: Journal<Entry>) : Journal<Entry> =
        let n = Journal.count log
        if n <= 2 * retention then log
        else
            Journal.since (n - retention) log
            |> Array.fold (fun acc e -> Journal.append (match Array.tryFindIndex (fun (t: Tag) -> t.Id = e.Tag) tags with Some i -> [ i ] | None -> []) e acc) Journal.empty

    let create (tags: Tag[]) : Alarms =
        { Tags = tags; States = Array.create tags.Length Alarm.initial; Log = Journal.empty }

    let tryFind (id: string) (a: Alarms) : int option = a.Tags |> Array.tryFindIndex (fun t -> t.Id = id)

    /// The readings of one moment (`values` in the order of the tags, `qualities` the same, a missing one is good) go through the alarm of every tag.
    let step (time: float) (values: float[]) (qualities: Quality[]) (a: Alarms) : Alarms =
        let states = Array.copy a.States
        let mutable log = a.Log
        for i in 0 .. a.Tags.Length - 1 do
            let quality = if i < qualities.Length then qualities.[i] else Good
            let (s, events) = Alarm.step a.Tags.[i].Limits states.[i] { Time = time; Value = values.[i]; Quality = quality }
            states.[i] <- s
            for e in events do
                log <- Journal.append [ i ] (entry a.Tags.[i] e) log
        { a with States = states; Log = compact a.Tags log }

    /// A person acknowledges the alarms of the tags the predicate picks (all of them: `fun _ -> true`; one area: `fun t -> t.Area = "Milling"`).
    let acknowledgeWhere (time: float) (pick: Tag -> bool) (a: Alarms) : Alarms =
        let states = Array.copy a.States
        let mutable log = a.Log
        for i in 0 .. a.Tags.Length - 1 do
            if pick a.Tags.[i] then
                let (s, events) = Alarm.acknowledge time states.[i]
                states.[i] <- s
                for e in events do
                    log <- Journal.append [ i ] (entry a.Tags.[i] e) log
        { a with States = states; Log = compact a.Tags log }

    let acknowledge (time: float) (id: string) (a: Alarms) : Alarms = acknowledgeWhere time (fun t -> t.Id = id) a

    /// What happened to one tag, newest first: the chain of that tag, not the journal of the plant.  Within `retention` entries of the plant.
    let history (id: string) (a: Alarms) : Entry list =
        match tryFind id a with
        | Some i -> Journal.chain i a.Log
        | None -> []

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
