module AdventOfCode.AdventOfCode2021.Eighth

open System.Collections.Generic
open System.IO
open System

let readFile() =
    let items = File.ReadAllLines("../../../input8")
    let output =
        items
        |> Seq.map(fun s -> s.Split(" | "))
        |> Seq.map(fun s -> s |> Array.head, s |> Array.last)
        |> Seq.map(fun (i, o) -> i.Split(" "), o.Split(" "))
    output
    
let decodeDisplay() =
    let readings = readFile()
    let numbersScores = [42; 17; 34; 39; 30; 37; 41; 25; 49; 45]
    
    let charactersOccurences =
       readings
       |> Seq.map(fun (i, _) ->
           let chars =
            i |> Seq.concat
           let occ = chars |> Seq.distinct |> Seq.map(fun d -> d, chars |> Seq.filter(fun f -> f = d) |> Seq.length )
           occ |> Seq.toList
        )
       |> Seq.toList
       
    let scores =
        readings
        |> Seq.mapi(fun i line ->
            let occ = charactersOccurences.[i]            
            line
            |> snd
            |> Seq.map(fun str ->
                str
                |> Seq.map(fun ch ->
                    occ |> Seq.find(fun (x, y) -> x = ch) |> snd)
                |> Seq.sum
                )
                |> Seq.toList
            )            
        |>Seq.toList
    
    let decode =
        scores
        |> Seq.map(fun line ->
                line
                |> Seq.map(fun score ->
                    numbersScores |> List.findIndex(fun f -> f = score)
                )
                |> Seq.map string
                |> String.Concat
                |> int
            )
        |> Seq.sum
    decode 