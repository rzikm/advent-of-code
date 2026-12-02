module AoC202602

open AdventOfCode
open FSharpPlus
open FParsec

type Waypoint =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet

let parser =
    many1 (
        choice [ charReturn 'r' Red
                 charReturn 'o' Orange
                 charReturn 'y' Yellow
                 charReturn 'g' Green
                 charReturn 'b' Blue
                 charReturn 'v' Violet ]
    )

let waypointToInt = function
    | Red -> 0
    | Orange -> 1
    | Yellow -> 2
    | Green -> 3
    | Blue -> 4
    | Violet -> 5

let getAdvance current next = 
        let m = current % 6
        let n = waypointToInt next
        if m < n then
            - m + n
        else
            - m + 6 + n
let solve1 input = 
    input
    |> List.fold (fun acc x -> acc + getAdvance acc x) 0

let solve2 input =
    input
    |> List.sortByDescending (fun wp -> if wp = Red then 6 else waypointToInt wp)
    |> solve1

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    [<Theory>]
    [<InlineData("obbvb", 16)>]
    [<InlineData("roygbv", 11)>]
    [<InlineData("vbgyor", 30)>]
    [<InlineData("vvvvvv", 35)>]
    let ``Example part 1`` input expected =
        testPart1 solution [| input |] |> should equal expected

    [<Theory>]
    [<InlineData("rybryb", 32)>]
    [<InlineData("vrvbvg", 33)>]
    [<InlineData("groovyyoyo", 55)>]
    [<InlineData("roygbvroygbvroygbv", 103)>]
    let ``Example part 2`` input expected =
        testPart2 solution [| input |] |> should equal expected
