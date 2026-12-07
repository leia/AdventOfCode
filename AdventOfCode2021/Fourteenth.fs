module AdventOfCode.AdventOfCode2021.Fourteenth

open System.Collections.Generic
open System.IO
open System
open System.Text

let readFile() =
    File.ReadAllLines("../../../input14")


let rules =
    readFile() 
    |> Seq.skip 2
    |> Seq.map (fun l -> (l.[0], l.[1]), l.[6])
    |> Map.ofSeq

let addCount key n map =
    map
    |> Map.change key (function
        | Some x -> Some(x + n)
        | None -> Some n)

let expand (pairs, counts) =
    pairs
    |> Map.fold
        (fun (p: Map<char * char, int64>, c: Map<char, int64>) (c1, c2) n ->
            let ins = rules.[c1, c2]

            // Replace each (c1, c2) pair with a (c1, ins) and a (c2, ins)
            p
            |> addCount (c1, ins) n
            |> addCount (ins, c2) n
            |> addCount (c1, c2) -n,
            addCount ins n c)
        (pairs, counts)

let score (counts: Map<char, int64>) =
    counts
    |> Seq.map(fun f -> f.Value)
    |> fun v -> Seq.max v - Seq.min v

let countMap seq =
    seq
    |> Seq.countBy id
    |> Map.ofSeq
    |> Map.map (fun _ v -> int64 v)

let expansionCounts template =
    let templatePairs = Seq.pairwise template |> countMap
    let templateCounts = countMap template
    Seq.unfold (fun (p, c) -> Some(c, expand (p, c))) (templatePairs, templateCounts)

let part1 = readFile() |> Seq.head |> expansionCounts |> Seq.item 10 |> score
let part2 = readFile() |> Seq.head |> expansionCounts |> Seq.item 40 |> score