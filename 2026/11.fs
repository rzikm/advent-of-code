module AoC202611

open AdventOfCode
open FSharpPlus
open FParsec

type Instruction =
    | Add of int64
    | Sub of int64

type Condition =
    | LessThan of int64
    | GreaterThan of int64

let parser =
    let pInstr =
        let pAdd = pstring "acc = acc + " >>. pint64 |>> Add
        let pSub = pstring "acc = " >>. pint64 .>> pstring " - acc" |>> Sub
        pAdd <|> pSub

    let pCond =
        let pLessThan = pstring "if acc < " >>. pint64 |>> LessThan
        let pGreaterThan = pstring "if acc > " >>. pint64 |>> GreaterThan
        pLessThan <|> pGreaterThan

    let pLine = pInstr .>>. opt (skipChar ' ' >>. pCond) .>> skipRestOfLine false

    ParseUtils.lines pLine .>> eof

let eval cond acc =
    match cond with
    | Some (LessThan x) -> acc < x
    | Some (GreaterThan x) -> acc > x
    | None -> true

let solve1 input =
    List.fold
        (fun acc (instr, cond) ->
            if eval cond acc then
                match instr with
                | Add x -> acc + x
                | Sub x -> x - acc
            else
                acc)
        2026
        input

let solve2 input =
    let splitCondition condition range =
        let lo, hi = range
        let taken =
            match condition with
            | None -> Some range
            | Some (LessThan x) -> Range.tryIntersect range (lo, x)
            | Some (GreaterThan x) -> Range.tryIntersect range (x + 1L, hi)

        let skipped =
            match taken with
            | Some takenRange -> Range.diff range takenRange
            | None -> [ range ]

        taken, skipped

    let calcPrevRange instr (lo, hi) =
        match instr with
        | Add x -> lo - x, hi - x
        | Sub x -> x - hi + 1L, x - lo + 1L

    let step (instr, condition) ranges =
        let taken =
            ranges
            |> List.choose (fun range ->
                calcPrevRange instr range
                |> splitCondition condition
                |> fst)

        let skipped =
            ranges
            |> List.collect (fun range -> splitCondition condition range |> snd)

        Range.unionMany (taken @ skipped)

    List.foldBack (fun instr ranges -> step instr ranges) input [ (2026, 2027) ]
    |> List.sumBy Range.length
    |> int64

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input =
        [| "acc = acc + 48 if acc < 460"
           "acc = 1538 - acc"
           "acc = 2109 - acc if acc > 1055"
           "acc = acc + 513"
           "acc = acc + -8 if acc > 1554"
           "acc = 3937 - acc"
           "acc = 4773 - acc if acc > 2385"
           "acc = acc + 1 if acc > 2380"
           "acc = 4765 - acc if acc < 2382"
           "acc = acc + -1 if acc < 2384"
           "acc = 4769 - acc if acc < 2385"
           "acc = acc + -359" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 3545L

    [<Fact>]
    let ``Example part 2`` () =
        testPart2 solution input |> should equal 40L
