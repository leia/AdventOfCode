module AdventOfCode.AdventOfCode2023.day16

let getGrid (lines: string seq) =
    lines
    |> Seq.mapi (fun y s -> s |> Seq.mapi (fun x c -> (x, y), c))
    |> Seq.collect id
    |> Map.ofSeq
        
    
let firstPart(data: string seq) =
    let grid = getGrid data
    let allIndexes = grid |> Map.keys |> set
    
    allIndexes |> ignore
    0


let secondPart(data: string seq) = ()