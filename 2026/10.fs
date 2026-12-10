module AoC202610

open AdventOfCode
open FSharpPlus
open FParsec

type Cell =
    | Path
    | Crystal
    | Robot
    | Shelter

let parser =
    let pRegion =
        ParseUtils.gridOf [ '.', Path
                            '#', Crystal
                            '@', Robot
                            'S', Shelter ]

    sepEndBy1 pRegion spaces

let makeFloodMaps region shelters =
    let fNeighbors = Graph.Grid.makeFNeighbors region (fun (fromPos, _) (toPos, toCell) ->
        if toCell <> Crystal then
            Some(Tuple2.manhattanDist fromPos toPos)
        else
            None)
    shelters |> List.map (fun pos ->
        Graph.flood fNeighbors pos |> Map.ofSeq
    )

let solveRegion region =
    let robots =
        Array.allIndexes2d region |> Seq.filter (fun (x, y) -> Array.item2dp (x, y) region = Robot) |> Seq.toList

    let shelters =
        Array.allIndexes2d region |> Seq.filter (fun (x, y) -> Array.item2dp (x, y) region = Shelter) |> Seq.toList

    let floodMaps = makeFloodMaps region shelters

    List.zip robots floodMaps |> List.sumBy (fun (robot, floodMap) ->
        Map.find robot floodMap |> int64)

let solveRegion2 region =
    let robots =
        Array.allIndexes2d region |> Seq.filter (fun (x, y) -> Array.item2dp (x, y) region = Robot) |> Seq.toList

    let shelters =
        Array.allIndexes2d region |> Seq.filter (fun (x, y) -> Array.item2dp (x, y) region = Shelter) |> Seq.toList

    let floodMaps = makeFloodMaps region shelters

    let fHeuristic robots = List.zip robots floodMaps |> List.map (fun (robot, floodMap) -> Map.find robot floodMap) |> List.max

    let fNeighbors robots =
        [ (0, 1); (1, 0); (0, -1); (-1, 0) ]
        |> Seq.map (fun dir ->
            let newRobots =
                robots
                |> List.map (fun pos ->
                    let newPos = Tuple2.add pos dir

                    if Array.item2dp newPos region <> Crystal then
                        newPos
                    else
                        pos)

            newRobots, 1)

    Graph.aStar fHeuristic fNeighbors ((=) shelters) [ robots ]
    |> Option.get
    |> snd
    |> int64

let solve1 input =
    input |> List.map solveRegion |> List.reduce (*)

let solve2 input = input |> List.map solveRegion2 |> List.reduce (*)

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input =
        [| "###################"
           "#@#...#@....#@....#"
           "#.#.#.#.###.#.#####"
           "#...#.#.#.#.#.#...#"
           "#.#####.#.#.#.#.#.#"
           "#....S#...#S#...#S#"
           "###################"
           ""
           "#########################"
           "#@..#.#@....#@..#.#@....#"
           "#.###.#.#####.#.#.#####.#"
           "#.....#.#...#.#.#.#.#...#"
           "#####.#.#.###.###.#.#.###"
           "#....S#....S#....S#....S#"
           "#########################"
           ""
           "#########################"
           "#@..#...#@....#.#@......#"
           "#.#.#.#.#.#####.#.#.#####"
           "#.#...#.#.#.....#.#.....#"
           "#.#######.#.###.#.#####.#"
           "#...#...#.#...#.#.#...#.#"
           "#.#.#.###.###.#.#.###.#.#"
           "#.#....S#.....#S#...#..S#"
           "#########################" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 48384L

    [<Fact>]
    let ``Example part 2`` () =
        testPart2 solution input |> should equal (21 * 16 * 34 |> int64)
