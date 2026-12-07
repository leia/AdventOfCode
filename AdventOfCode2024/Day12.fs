module AdventOfCode.AdventOfCode2024.Day12

let private getMap(input: string seq) =
    let res =
        input
        |> Seq.map (fun x -> x.Split(" ") |> Seq.toList)
        |> Seq.toList
    res
    
let firstPart(input: string seq) = ()

let secondPart(input: string seq) = ()