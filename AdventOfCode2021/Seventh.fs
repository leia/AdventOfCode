module AdventOfCode.AdventOfCode2021.Seventh

open System.Collections.Generic
open System.IO
open System

let readFile() =
    let items = File.ReadAllText("../../../input7")
    items.Split(",") |> Seq.map int
    
let getFuelConsumption() =
    let factorial n: bigint =
        match n with
        | 0 -> 1 |> bigint
        | 1 -> 1 |> bigint
        | _ -> [1..n] |> Seq.reduce (+) |> bigint
    let horizontalPositions = readFile()
    let max = horizontalPositions |> Seq.max
    let min = horizontalPositions |> Seq.min
    
    let occurences = horizontalPositions |> Seq.distinct |> Seq.map(fun d -> d, horizontalPositions |> Seq.filter(fun f -> f = d) |> Seq.length )
    
    let result =
        seq {min..max}
        |> Seq.map(fun possiblePosition ->
                let sum =
                    occurences
                    |> Seq.map(fun (currentPosition, occ) -> (factorial (abs (possiblePosition - currentPosition))) * (occ |> bigint))
                    |> Seq.sum
                possiblePosition, sum
            )
        |> Seq.minBy snd
    
    result