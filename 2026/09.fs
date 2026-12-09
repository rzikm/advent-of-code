module AoC202609

open AdventOfCode
open FSharpPlus
open FParsec

type Tile =
    | Obstruction
    | Damage
    | Vertical
    | Horizontal
    | DownRight
    | DownLeft
    | UpRight
    | UpLeft

let parser =
    ParseUtils.gridOf [ '#', Obstruction
                        '.', Damage
                        '|', Vertical
                        '-', Horizontal
                        'F', DownRight
                        '7', DownLeft
                        'L', UpRight
                        'J', UpLeft ]

let score grid =
    let scoreTile =
        function
        | Obstruction -> 0
        | Damage -> 0
        | Vertical -> 2
        | Horizontal -> 3
        | DownRight -> 5
        | DownLeft -> 7
        | UpRight -> 11
        | UpLeft -> 13

    grid |> Array.fold2d (fun x y acc tile -> acc + int64 (1 + x * 1000 + y) * int64 (scoreTile tile)) 0L

type Dir =
    | Up
    | Down
    | Left
    | Right

let dirToVector =
    function
    | Up -> (0, -1)
    | Down -> (0, 1)
    | Left -> (-1, 0)
    | Right -> (1, 0)

let flipDirection =
    function
    | Up -> Down
    | Down -> Up
    | Left -> Right
    | Right -> Left

let tileToDirs =
    function
    | Vertical -> [ Up; Down ]
    | Horizontal -> [ Left; Right ]
    | DownRight -> [ Down; Right ]
    | DownLeft -> [ Down; Left ]
    | UpRight -> [ Up; Right ]
    | UpLeft -> [ Up; Left ]
    | Obstruction -> []
    | Damage -> []

let getTileCandidates grid x y =
    let candidates = [ Vertical; Horizontal; DownRight; DownLeft; UpRight; UpLeft ]

    let requiredConnections =
        [ Up; Down; Left; Right ]
        |> List.filter (fun d ->
            let neighborTile =
                Array.tryItem2dp (Tuple2.add (x, y) (dirToVector d)) grid |> Option.defaultValue Obstruction

            tileToDirs neighborTile |> List.contains (flipDirection d))

    let forbiddenConnections =
        [ Up; Down; Left; Right ]
        |> List.filter (fun d ->
            let neighborTile =
                Array.tryItem2dp (Tuple2.add (x, y) (dirToVector d)) grid |> Option.defaultValue Obstruction

            neighborTile <> Damage && tileToDirs neighborTile |> List.contains (flipDirection d) |> not)

    candidates
    |> List.filter (fun c ->
        let dirs = tileToDirs c
        List.forall (fun d -> List.contains d dirs) requiredConnections
        && List.forall (fun d -> List.contains d dirs |> not) forbiddenConnections
    )

let fillTile grid x y tile =
    match tile with
    | Damage ->
        let candidates = getTileCandidates grid x y

        match candidates |> List.tryExactlyOne with
        | Some x -> x
        | _ -> Damage
    | tile -> tile

let solve1 input =
    let (grid, _, _) =
        Utils.loopUntilRepeat (fun grid -> Array.map2d (fillTile grid) grid) input

    score grid

[<TailCall>]
let rec findLoopLength grid acc startPos pos prevPos =
    let neighbors =
        tileToDirs (Array.item2dp pos grid)
        |> List.map (fun d -> Tuple2.add pos (dirToVector d))
        |> List.filter (fun p -> p <> prevPos)

    match neighbors with
    | [] -> None
    | [ x ] when x = startPos -> Some acc
    | x :: _ when pos = startPos -> findLoopLength grid (acc + 1) startPos x pos
    | [ x ] -> findLoopLength grid (acc + 1) startPos x pos
    | _ -> failwith "Unexpected neighbor configuration"


let tileToChar =
    function
    | Vertical -> '|'
    | Horizontal -> '-'
    | DownRight -> 'F'
    | DownLeft -> '7'
    | UpRight -> 'L'
    | UpLeft -> 'J'
    | Obstruction -> '#'
    | Damage -> '.'

let gridToString grid =
    Array.map (Array.map tileToChar >> System.String) grid |> String.concat "\n"

let solve2 input =
    let targetLoopSize =
        input |> Array.sumBy (fun row -> row |> Array.sumBy (fun tile -> if tile <> Obstruction then 1 else 0))

    let getLoopSize startPos grid = findLoopLength grid 1 startPos startPos startPos

    let hasShortLoop startPos grid =
        match getLoopSize startPos grid with
        | Some size when size < targetLoopSize -> true
        | _ -> false

    let rec loop grid =
        match Array.tryFindIndex2d (fun tile -> tile = Damage) grid with
        | None -> Some grid
        | Some (x, y) ->
            getTileCandidates grid x y
            |> List.tryPick (fun (tile) ->
                let (grid2, _, _) =
                    Array.mapAt2dp (x, y) (konst tile) grid
                    |> Utils.loopUntilRepeat (fun grid -> Array.map2d (fillTile grid) grid)

                let changed =
                    Array.allIndexes2d grid2
                    |> Seq.filter (fun (x, y) -> Array.item2dp (x, y) grid <> Array.item2dp (x, y) grid2)
                    |> Seq.toList

                if List.exists (fun pos -> hasShortLoop pos grid2) changed then
                    None
                else
                    loop grid2)

    let (grid, _, _) =
        Utils.loopUntilRepeat (fun grid -> Array.map2d (fillTile grid) grid) input

    loop grid |> Option.get |> score

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input = [| "...#.."; "......"; "F...F."; "L..7.."; "......"; "...#.." |]

    let input2 =
        [| ".........."
           ".|.F..|..."
           "..|....-.."
           "...L.F-..J"
           "L...#...-."
           ".....-...|"
           "..7#L..|.."
           "|........."
           "..||..-.-."
           ".........." |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal 290521L

    [<Fact>]
    let ``Example part 2 - small`` () =
        testPart2 solution input |> should equal 662985L

    [<Fact>]
    let ``Example part 2 - large`` () =
        testPart2 solution input2 |> should equal 2663193L
    