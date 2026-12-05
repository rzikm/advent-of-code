module AoC202605

open AdventOfCode
open FSharpPlus
open FParsec

type Button =
    | Number of int
    | Mult of int
    | Div of int
    | Replace of int * int
    | Oct
    | Backspace

let parser =
    let pButton =
        let betweenBrackets p =
            attempt <| (skipChar '[' >>. p .>> skipChar ']')

        choice
            [ betweenBrackets pint32 |>> Number
              betweenBrackets (skipChar '*' >>. pint32) |>> Mult
              betweenBrackets (skipChar '/' >>. pint32) |>> Div
              betweenBrackets (pint32 .>> skipString "->" .>>. pint32) |>> Replace
              pstring "[oct]" >>% Oct
              pstring "[bksp]" >>% Backspace ]

    sepEndBy1 pButton spaces

let apply value button =
    let defaultIfEmpty defaultValue seq =
        if Seq.isEmpty seq then Seq.singleton defaultValue else seq

    match button with
    | Number n -> 10 * value + n
    | Mult n -> value * n
    | Div n -> value / n
    | Replace(a, b) ->
        Seq.unfold (fun (v, n) -> if v = 0 then None else Some((v % 10, n), (v / 10, n * 10))) (value, 1)
        |> defaultIfEmpty (0, 1)
        |> Seq.fold (fun acc (d, n) -> acc + (if d = a then b else d) * n) 0
    | Oct ->
        Seq.unfold (fun (v, n) -> if v = 0 then None else Some((v % 8, n), (v / 8, n * 10))) (value, 1)
        |> defaultIfEmpty (0, 1)
        |> Seq.sumBy (fun (d, n) -> d * n)
    | Backspace -> value / 10

let solve1 input =
    let fNeighbors (n, d) =
        match d with
        | 0 -> Seq.empty
        | _ -> input |> Seq.map (fun button -> (apply n button, d - 1), 1)

    Graph.flood fNeighbors (0, 3) |> Seq.map (fst >> fst) |> Seq.distinct |> Seq.sumBy int64

let solve2 input =
    let fNeighbors n =
        input |> Seq.map (fun button -> apply n button, 1) |> filter (fun (m, _) -> m < 10000)

    Graph.flood fNeighbors 0 |> Seq.map fst |> Seq.distinct |> Seq.sumBy int64

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input = [| "[9] [*9] [/2] [1->9] [oct] [bksp]" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 4268L

    [<Fact>]
    let ``Example part 2`` () =
        testPart2 solution input |> should equal 35332647L
