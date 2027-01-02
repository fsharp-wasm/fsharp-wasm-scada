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
        testCase "half is rounded up, as every writer of the platform does (it was rounded to even here: 12.5 was 12, 0.5 was 0)" <| fun () ->
            Expect.equal (Draw.fmt 0 12.5) "13" "12.5"
            Expect.equal (Draw.fmt 0 13.5) "14" "13.5"
            Expect.equal (Draw.fmt 0 0.5) "1" "0.5"
            Expect.equal (Draw.fmt 1 0.25) "0.3" "0.25"
            Expect.equal (Draw.fmt 0 -12.5) "-13" "away from zero"
        testCase "a value that is not a number is a dash, infinity is a sign and the infinity, and more than two decimals are two" <| fun () ->
            Expect.equal (Draw.fmt 1 nan) "–" "nan"
            Expect.equal (Draw.fmt 1 infinity) "∞" "infinity"
            Expect.equal (Draw.fmt 0 -infinity) "-∞" "minus infinity"
            Expect.equal (Draw.fmt 5 1.23456) "1.23" "capped at two"
            Expect.equal (Draw.fmt -1 7.6) "8" "negative decimals are none"
      ] ]
