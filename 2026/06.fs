module AoC202606

open AdventOfCode
open FSharpPlus
open FParsec

let parser =
    ParseUtils.lines (pint32 .>> skipChar '-' .>>. sepBy1 pint32 (skipChar ','))

let buildGrid input =
    let allNeighbors =
        input
        |> List.fold
            (fun acc (a, ns) ->
                let cns = Map.tryFind a acc |> Option.defaultValue []
                let acc = Map.add a (cns @ ns |> List.distinct) acc

                ns
                |> List.fold
                    (fun acc n ->
                        let cns = Map.tryFind n acc |> Option.defaultValue []
                        Map.add n (cns @ [ a ] |> List.distinct) acc)
                    acc)
            Map.empty

    let sideLen = sqrt <| Map.count allNeighbors


    let buildFirstRow neighbors =
        let (corners, edges, inner) =
            let (corners, other) = neighbors |> Map.partition (fun k n -> List.length n = 2)
            let (edges, inner) = other |> Map.partition (fun k n -> List.length n = 3)
            (corners, edges, inner)

        let rec f (row, corners, edges, inner) =
            match row with
            | [] ->
                let corner = corners |> Map.toSeq |> Seq.head |> fst
                let corners = Map.remove corner corners

                f ([ corner ], corners, edges, inner)
            | v :: _ when List.length (row) < sideLen - 1 ->
                let nextEdge = Map.find v neighbors |> List.find (fun n -> Map.containsKey n edges)

                let edges = Map.remove nextEdge edges

                f (nextEdge :: row, corners, edges, inner)
            | _ ->
                let nextCorner =
                    Map.find (List.head row) neighbors |> List.find (fun n -> Map.containsKey n corners)

                let corners = Map.remove nextCorner corners

                (nextCorner :: row, corners, edges, inner)

        let (row, _, _, _) = f ([], corners, edges, inner)
        row, row |> List.fold (fun acc v -> Map.remove v acc) neighbors

    let rec buildGrid (rows, neighbors) =
        match rows with
        | [] ->
            let (row, neighbors) = buildFirstRow neighbors
            buildGrid ([ row ], neighbors)
        | prevRow :: _ when List.length rows < sideLen ->
            let (nextRow, neighbors) =
                List.rev prevRow
                |> List.fold
                    (fun (row, neighbors) n ->
                        let next =
                            allNeighbors |> Map.find n |> List.find (fun x -> Map.containsKey x neighbors)

                        next :: row, Map.remove next neighbors)
                    ([], neighbors)

            buildGrid (nextRow :: rows, neighbors)

        | _ -> rows

    let grid = buildGrid ([], allNeighbors)
    grid, sideLen

let solve1 input =
    let (grid, sideLen) = buildGrid input
    grid |> List.item (sideLen / 2) |> List.item (sideLen / 2)

let solve2Ex input t t1 t2 t3 =
    let (grid, sideLen) = buildGrid input

    let orientations =
        [ fun (x, y) -> (x, y)
          fun (x, y) -> (-x, y)
          fun (x, y) -> (x, -y)
          fun (x, y) -> (-x, -y)

          fun (x, y) -> (y, x)
          fun (x, y) -> (-y, x)
          fun (x, y) -> (y, -x)
          fun (x, y) -> (-y, -x) ]

    let findPos n grid =
        let y = List.findIndex (fun row -> List.contains n row) grid
        let x = List.findIndex (fun col -> col = n) (List.item y grid)
        x, y

    let pos1 = findPos 1 grid
    let pos2 = findPos 2 grid
    let pos3 = findPos 3 grid
    let pos2026 = findPos t grid

    let (x, y) =
        orientations
        |> List.pick (fun f ->

            let pos1 = f pos1
            let pos2 = f pos2
            let pos3 = f pos3
            let pos2026 = f pos2026

            let d12 = Tuple2.sub pos2 pos1
            let d13 = Tuple2.sub pos3 pos1

            if d12 = Tuple2.sub t2 t1 && d13 = Tuple2.sub t3 t1 then
                Some <| Tuple2.add pos2026 (Tuple2.sub t1 pos1)
            else
                None)

    sprintf "%d,%d" x y

let solve2 input =
    solve2Ex input 2026 (47, 30) (29, 59) (56, 35)


let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input = [| "7-8"; "6-9,8"; "1-4,6"; "5-7,6,2"; "9-2,4"; "3-1"; "8-3" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 6

    [<Fact>]
    let ``Example part 2`` () =
        let grid = parseTestInput parser input
        solve2Ex grid 7 (11, 20) (10, 22) (12, 20) |> should equal "12,22"
