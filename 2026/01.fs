module AoC202601

open AdventOfCode
open FSharpPlus
open FParsec

let parser = ParseUtils.lines pint32

let solve1 input = List.countBy id input |> Seq.sortByDescending snd |> Seq.take 3 |> Seq.map fst |> Seq.reduce (*)

let solve2 input = List.countBy id input |> Seq.sortBy snd |> Seq.take 3 |> Seq.map fst |> Seq.reduce (*)

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input = [|
        "57"
        "57"
        "55"
        "57"
        "76"
        "78"
        "57"
        "45"
        "43"
        "78"
        "43"
        "76"
        "43"
        "78"
        "57"
        "45"
        "57"
        "76"
        "43"
        "43"
        "76"
    |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 186276

    [<Fact>]
    let ``Example part 2`` () =
        testPart2 solution input |> should equal 193050
