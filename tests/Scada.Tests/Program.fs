/// The .NET run of the suites: TAP on standard output, exit code = number of failures.  (The WasmGC run is WasmTests.fs.)
module FSharp.Wasm.Scada.Tests.Program

[<EntryPoint>]
let main _ =
    if Wasmecto.Runner.runAll (fun line -> printfn "%s" line) (DrawTests.suites @ TelemetryTests.suites @ PlcTests.suites @ MiningTests.suites @ MiningHmiTests.suites) = 0 then 0 else 1
