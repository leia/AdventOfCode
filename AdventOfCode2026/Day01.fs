module AdventOfCode2026.Day01

let processInput (input: string seq) = 
    input
    |> Seq.map int
    |> Seq.toArray

let firstPart (input: string seq) = 
    let res =
       input
       |> processInput
       |> Array.groupBy id
       |> Array.map (fun (k, v) -> k, Array.length v)
       |> Array.sortByDescending snd
       |> Array.take 3
       |> Array.map fst
       |> Array.fold (*) 1
    
    res

let secondPart (input: string seq) =
    let res =
       input
       |> processInput
       |> Array.groupBy id
       |> Array.map (fun (k, v) -> k, Array.length v)
       |> Array.sortBy snd
       |> Array.take 3
       |> Array.map fst
       |> Array.fold (*) 1    
    res
