namespace FSharp.Wasm.Scada.Mining.Hmi

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Telemetry
open FSharp.Wasm.Scada.Mining
open FSharp.Wasm.Scada.Mimic
open FSharp.Wasm.Scada.ControlRoom

/// What the pages of the control room read off the concentrator: an instrument by its tag, a drive, a group of drives.  What is the same for every plant (the words, the shapes) is `ControlRoom.Look`.
module Look =

    let private number = FSharp.Wasm.Scada.ControlRoom.Look.number
    let private levelTone = FSharp.Wasm.Scada.ControlRoom.Look.levelTone

    // ---- the instruments ---------------------------------------------------------------------------------------------------------------------------------------------

    let tag (id: string) : Tag = Points.all.[Points.index id].Tag

    /// The value of an instrument, read off the field.
    let value (p: Plant) (id: string) : float = Points.read id p.Field

    /// The value with its unit: `7 612 kW` is written `7612 kW`.
    let text (p: Plant) (id: string) : string =
        let t = tag id
        let v = number t.Decimals (value p id)
        if t.Unit = "" then v else v + " " + t.Unit

    /// How the alarm of an instrument looks: its tone follows its level, whether anyone has acknowledged it or not.
    let tone (p: Plant) (id: string) : Tone = levelTone p.Alarms.States.[Points.index id].Level

    let reading (p: Plant) (id: string) : Mimic.Reading = { Tag = id; Value = text p id; Tone = tone p id }

    /// A value between 0 and 1 across the range of the instrument.
    let fraction (p: Plant) (id: string) : float32 =
        let (lo, hi) = (tag id).Range
        if hi <= lo then 0.0f else float32 (max 0.0 (min 1.0 ((value p id - lo) / (hi - lo))))

    // ---- drives and groups ---------------------------------------------------------------------------------------------------------------------------------------------

    let activity (p: Plant) (i: int) : Activity =
        match p.Status i with
        | DriveStatus.Off -> Activity.Idle
        | DriveStatus.Starting -> Activity.Starting
        | DriveStatus.On -> Activity.Running
        | DriveStatus.Coasting -> Activity.Stopping
        | DriveStatus.Faulted -> Activity.Tripped

    let groupActivity (g: GroupState) : Activity =
        match g with
        | GroupState.Stopped | GroupState.Waiting -> Activity.Idle
        | GroupState.Starting -> Activity.Starting
        | GroupState.Running -> Activity.Running
        | GroupState.Stopping -> Activity.Stopping
        | GroupState.Tripped -> Activity.Tripped

    let groupChip (g: GroupState) : Shell.Chip =
        match g with
        | GroupState.Stopped -> { Text = "Stopped"; Tone = Shell.Neutral }
        | GroupState.Waiting -> { Text = "Waiting"; Tone = Shell.Warn }
        | GroupState.Starting -> { Text = "Starting"; Tone = Shell.Warn }
        | GroupState.Running -> { Text = "Running"; Tone = Shell.Good }
        | GroupState.Stopping -> { Text = "Stopping"; Tone = Shell.Warn }
        | GroupState.Tripped -> { Text = "Tripped"; Tone = Shell.Alert }

    let areaGroup (p: Plant) (area: string) : GroupState = p.Group (Control.groupOfArea area).Name

    /// What the plant as a whole is doing, in one pill.
    let plantChip (p: Plant) : Shell.Chip =
        let states = Control.groups |> List.map (fun g -> p.Group g.Name)
        let any s = List.contains s states
        if p.EmergencyStopped then { Text = "Emergency stop"; Tone = Shell.Alert }
        elif any GroupState.Tripped then { Text = "Plant tripped"; Tone = Shell.Alert }
        elif List.forall (fun s -> s = GroupState.Running) states then { Text = "Plant running"; Tone = Shell.Good }
        elif List.forall (fun s -> s = GroupState.Stopped) states then { Text = "Plant stopped"; Tone = Shell.Neutral }
        elif any GroupState.Stopping && not (any GroupState.Starting) then { Text = "Plant stopping"; Tone = Shell.Warn }
        else { Text = "Plant starting"; Tone = Shell.Warn }
