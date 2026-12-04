module AoC202604

open AdventOfCode
open FSharpPlus
open FParsec

type Instruction =
    | Red
    | Green
    | Blue
    | Yellow
    | Orange
    | Violet
    | Wildcard

let parser =
    let parseInstruction =
        ParseUtils.lineOf [ 'r', Red
                            'g', Green
                            'b', Blue
                            'y', Yellow
                            'o', Orange
                            'v', Violet
                            '?', Wildcard ]

    ParseUtils.lines parseInstruction

let tryMatch instructions label =
    let rec f instr usedInstrRev label =
        match instr, label with
        | _, [] -> Some (List.rev usedInstrRev @ instr)
        | [], _ -> f (List.rev usedInstrRev) [] label
        | i::is, l::ls->
            if i = Wildcard then f is (l::usedInstrRev) ls
            else if l = Wildcard || i = l then f is (i::usedInstrRev) ls
            else None

    f instructions [] label

let solveOne label =
    Seq.initInfinite id
    |> Seq.pick (fun c -> tryMatch (List.take (c + 1) label) label)
    |> List.length

let solve1 input = List.sumBy solveOne input

let solve2 input = List.concat input |> solveOne

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    [<Theory>]
    [<InlineData("?r", "?rv", "vr")>]
    [<InlineData("?", "???", "?")>]
    [<InlineData("rgbr", "rgbb", null)>]
    let ``Test matches`` instructions label expected =
        let parse s = 
            match runParserOnString parser () "input" s with
            | Success (res, _, _) -> res |> List.head
            | _ -> failwith "Failed to parse instructions"

        let label = parse label
        let instr = parse instructions
        let expected =
            match expected with
            | null -> None
            | s -> Some (parse s)

        tryMatch instr label |> should equal expected


    [<Theory>]
    [<InlineData("rgbrgbrgbr", 3)>]
    [<InlineData("?rv", 2)>]
    [<InlineData("o??v???y", 5)>]
    [<InlineData("??bg?v??", 4)>]
    [<InlineData("??b?????", 1)>]
    [<InlineData("???", 1)>]
    let ``Example part 1`` input expected =
        testPart1 solution [| input |] |> should equal expected

//     [<Fact>]
//     let ``Example part 2`` () =
//         testPart2 solution input |> should equal 0
