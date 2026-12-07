module AoC202607

open AdventOfCode
open FParsec
open System

type Instruction =
    | At of (int * int)
    | From of (int * int) * string
    | Between of string * string

let parser =
    let label = many1Chars (satisfy (fun c -> not <| System.Char.IsWhiteSpace c))

    let delta =
        let pOne =
            pipe2 ((pchar '+' >>% 1) <|> (pchar '-' >>% -1)) pint32 (fun s n -> s * n)

        pOne .>> skipChar ',' .>>. pOne

    let coords = pint32 .>> skipChar ',' .>>. pint32

    let parseAt = skipString " is at " >>. coords |>> At

    let parseFrom =
        skipString " is " >>. delta .>> skipString " from " .>>. label |>> From

    let parseBetween =
        skipString " is between " >>. label .>> skipString " and " .>>. label |>> Between

    ParseUtils.lines (
        label
        .>>. choice [ parseAt
                      parseBetween
                      parseFrom ]
    )
    .>> eof

type private Equation =
    { coefficients: Map<string, bigint>
      x: bigint
      y: bigint }

// Convert each instruction into a linear equation, then eliminate every location except the target.
// The same integer coefficient operations solve both coordinate axes, with fractions deferred until formatting.
let private solve target input =
    let addCoefficient label value coefficients =
        Map.change
            label
            (fun previous ->
                let sum = Option.defaultValue 0I previous + value
                if sum = 0I then None else Some sum)
            coefficients

    let equation label instruction =
        let terms, (x, y) =
            match instruction with
            | At (x, y) -> [ label, 1I ], (bigint x, bigint y)
            | From ((x, y), source) -> [ label, 1I; source, -1I ], (bigint x, bigint y)
            | Between (a, b) -> [ label, 2I; a, -1I; b, -1I ], (0I, 0I)

        { coefficients = List.fold (fun acc (name, value) -> addCoefficient name value acc) Map.empty terms
          x = x
          y = y }

    let normalize row =
        let gcd =
            row.coefficients
            |> Map.fold (fun gcd _ value -> System.Numerics.BigInteger.GreatestCommonDivisor(gcd, value)) 0I
            |> fun gcd -> System.Numerics.BigInteger.GreatestCommonDivisor(gcd, row.x)
            |> fun gcd -> System.Numerics.BigInteger.GreatestCommonDivisor(gcd, row.y)

        if gcd <= 1I then
            row
        else
            { coefficients = Map.map (fun _ value -> value / gcd) row.coefficients
              x = row.x / gcd
              y = row.y / gcd }

    let eliminate label pivot row =
        match Map.tryFind label row.coefficients with
        | None -> row
        | Some factor ->
            let pivotFactor = Map.find label pivot.coefficients
            let scaled = Map.map (fun _ value -> value * pivotFactor) row.coefficients

            { coefficients =
                pivot.coefficients
                |> Map.fold (fun acc name value -> addCoefficient name (-factor * value) acc) scaled
              x = row.x * pivotFactor - pivot.x * factor
              y = row.y * pivotFactor - pivot.y * factor }
            |> normalize

    // Keep the target until last so free variables elsewhere cannot obscure whether it is determined.
    let rec eliminateOthers rows =
        let counts =
            rows
            |> List.fold
                (fun counts row ->
                    row.coefficients
                    |> Map.fold
                        (fun counts label _ ->
                            if label = target then counts
                            else Map.change label (fun count -> Some(Option.defaultValue 0 count + 1)) counts)
                        counts)
                Map.empty

        if Map.isEmpty counts then
            rows
        else
            let label = counts |> Map.toSeq |> Seq.minBy snd |> fst
            let pivotIndex, pivot =
                rows
                |> List.indexed
                |> List.filter (fun (_, row) -> Map.containsKey label row.coefficients)
                |> List.minBy (fun (_, row) -> Map.count row.coefficients)

            rows
            |> List.indexed
            |> List.choose (fun (index, row) -> if index = pivotIndex then None else Some(eliminate label pivot row))
            |> eliminateOthers

    let remaining = input |> List.map (fun (label, instruction) -> equation label instruction) |> eliminateOthers

    if remaining |> List.exists (fun row -> Map.isEmpty row.coefficients && (row.x <> 0I || row.y <> 0I)) then
        failwith "Inconsistent location instructions"

    let targetRows = remaining |> List.filter (fun row -> Map.containsKey target row.coefficients)

    let answer =
        match targetRows with
        | [] -> failwithf "The coordinates of %s are not uniquely determined" target
        | row :: _ -> row

    let denominator = Map.find target answer.coefficients

    if targetRows |> List.exists (fun row ->
        let factor = Map.find target row.coefficients
        row.x * denominator <> answer.x * factor || row.y * denominator <> answer.y * factor) then
        failwith "Inconsistent location instructions"

    let formatFraction numerator denominator =
        let divisor = System.Numerics.BigInteger.GreatestCommonDivisor(numerator, denominator)
        let numerator, denominator = numerator / divisor, denominator / divisor
        let numerator, denominator = if denominator < 0I then -numerator, -denominator else numerator, denominator
        if denominator = 1I then string numerator else sprintf "%O/%O" numerator denominator

    sprintf "%s,%s" (formatFraction answer.x denominator) (formatFraction answer.y denominator)

let solve1 input = solve "SHOVEL" input

let solve2 input = solve "X" input

let solution = makeSolution () parser solve1 solve2

module Tests =
    open Xunit
    open FsUnit.Xunit

    let input =
        [| "A is at 10606,13707"
           "B is +17,-161 from A"
           "C is -91,+60 from D"
           "E is at 10379,13888"
           "G is +0,-0 from H"
           "SHOVEL is between F and C"
           "F is at 9960,13817"
           "D is between E and B" |]

    [<Fact>]
    let ``Example part 1`` () =
        testPart1 solution input |> should equal "10185,13797"