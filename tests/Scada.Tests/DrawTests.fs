/// The tests of the text that a gauge writes for a value (`Draw.fmt`): decimals, the minus, and a value larger than an int holds.  Written with Wasmecto, run under .NET and as WebAssembly GC.
module FSharp.Wasm.Scada.Tests.DrawTests

open Wasmecto
open FSharp.Wasm.Scada.Hmi

let suites =
    [ testList "Hmi.Draw.fmt" [
        testCase "a value is written with the decimals asked, and a negative that rounds to zero has no minus" <| fun () ->
            Expect.equal (Draw.fmt 1 12.34) "12.3" "one decimal"
            Expect.equal (Draw.fmt 2 5.0) "5.00" "two decimals, a zero in front of a small fraction"
            Expect.equal (Draw.fmt 2 5.03) "5.03" "a fraction below ten"
            Expect.equal (Draw.fmt 0 12.6) "13" "none"
            Expect.equal (Draw.fmt 1 -0.04) "0.0" "no minus for zero"
            Expect.equal (Draw.fmt 1 -12.34) "-12.3" "negative"
        testCase "a value larger than an int holds is written as it is (it was 214748364.7 for a billion)" <| fun () ->
            Expect.equal (Draw.fmt 1 1.0e9) "1000000000.0" "a billion, one decimal"
            Expect.equal (Draw.fmt 0 3.0e9) "3000000000" "three billion, none"
            Expect.equal (Draw.fmt 2 2.5e8) "250000000.00" "two decimals"
            Expect.equal (Draw.fmt 1 -4.0e9) "-4000000000.0" "negative"
        testCase "half is rounded to even, as it was (the move to Data.Format will round it up: one behaviour change, to be announced then)" <| fun () ->
            Expect.equal (Draw.fmt 0 12.5) "12" "12.5"
            Expect.equal (Draw.fmt 0 13.5) "14" "13.5"
      ] ]
