module AdventOfCode.AdventOfCode2022.day6

open System

let firstPart(data: string seq) =
    let r =
        (data
        |> String.concat "").ToCharArray()
        |> Seq.indexed
        |> Seq.windowed(14)
        |> Seq.find(fun f -> f.Length = (f |> Array.distinctBy snd).Length)
        |> Seq.map fst
        |> Seq.max
    
    r+1
    

let secondPart(data: string seq) = ()