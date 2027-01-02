/// The WasmGC run of the suites.  A compiled module exports the functions of its last file, so this file exports `wasmecto_run`;
/// the module's initialiser has registered the suites by the time the host calls it.
module FSharp.Wasm.Scada.Tests.WasmTestsMain

open Wasmecto.Runner

do register (FSharp.Wasm.Scada.Tests.DrawTests.suites @ FSharp.Wasm.Scada.Tests.TelemetryTests.suites @ FSharp.Wasm.Scada.Tests.PlcTests.suites @ FSharp.Wasm.Scada.Tests.MiningTests.suites @ FSharp.Wasm.Scada.Tests.MiningHmiTests.suites)

let wasmecto_run () : int = runRegistered ()
