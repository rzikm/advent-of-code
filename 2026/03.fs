module AoC202603

open AdventOfCode
open FSharpPlus
open FParsec

type Cell =
    | Tree
    | Empty

let parser =
    ParseUtils.grid (
        choice [ charReturn '#' Tree
                 charReturn '.' Empty ]
    )

let solve fFilter input =
    let isTree (x, y) = Array.tryItem2d x y input = Some Tree
    let treeCoords = Array.allIndexes2d input |> Seq.filter isTree
    let byLine = treeCoords |> Seq.groupBy snd |> Map.ofSeq

    let allSquaresFromPoint (x, y) =
        treeCoords
        |> Seq.map (fun (tx, ty) -> (x, y), (tx, ty))
        |> Seq.filter (fun ((x, y), (tx, ty)) ->
            let pDir = Tuple2.sub (tx, ty) (x, y) |> Tuple2.rotRight
            fFilter (x, y) (tx, ty) && isTree (Tuple2.add (x, y) pDir) && isTree (Tuple2.add (tx, ty) pDir))

    treeCoords |> Seq.collect allSquaresFromPoint |> Seq.length

let solve1 = solve (fun (x, y) (tx, ty) -> x < tx && y = ty)

let solve2 = solve (fun (x, y) (tx, ty) -> x < tx && y <= ty)

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input = [| "#.#.#"; "....."; "#.#.#"; "....."; "#.#.#" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 5

    [<Fact>]
    let ``Example part 2`` () =
        testPart2 solution input |> should equal 6
