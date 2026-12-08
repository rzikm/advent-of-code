module AoC202608

open AdventOfCode
open FSharpPlus
open FParsec

let parser =
    pipe3
        (skipString "Seed: " >>. restOfLine true)
        (skipString "Password start: " >>. pint32 .>> skipRestOfLine true)
        (skipString "Password length: " >>. pint32 .>> skipRestOfLine true)
        (fun seed start length -> seed, start, length)

let generator seed =
    Utils.memoizerec (fun frec n ->
        if n <= (int64 <| String.length seed) then
            String.item (int n - 1) seed
        else
            // after step N, we have added total N * (N + 1) / 2 characters
            // find the step when char at n was added
            // C = N * (N + 1) / 2
            // N = (-1 + sqrt(1 + 8 * C)) / 2
            let offset = n - (int64 <| String.length seed)
            let step = ceil ((-1.0 + sqrt (1.0 + 8.0 * float offset)) / 2.0) |> int64

            // the characters are added at reverse order in each step
            let prevTotal = step * (step + 1L) / 2L
            let indexInStep = offset - prevTotal
            frec (step - indexInStep))

let solve1 (seed, start, length) =
    let gen = generator seed
    [ int64 start .. int64 start + int64 length - 1L ] |> List.map gen |> String.ofList

let solve2 (seed, start, length) =
    let gen = generator seed
    let start = int64 start + 100000000000000L
    [ start .. start + int64 length - 1L ] |> List.map gen |> String.ofList

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input = [| "Seed: abcde"; "Password start: 60"; "Password length: 8" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal "dceacbed"

    [<Fact>]
    let ``Expansion test`` () =
        let gen = generator "abcde"

        "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc"
        |> String.iteri (fun i c -> (i, gen (int64 i + 1L)) |> should equal (i, c))

    [<Fact>]
    let ``Example part 2`` () =
        testPart2 solution input |> should equal "edebcaac"
