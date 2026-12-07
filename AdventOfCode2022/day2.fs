module AdventOfCode.AdventOfCode2022.day2

let (=>) op me =
    let choiceScore =
        match me with
        | "X" -> 1
        | "Y" -> 2
        | "Z" -> 3
        | _ -> 0
        
    let drawScore =
        match op, me with
        | "A", "X"
        | "B", "Y"
        | "C", "Z" -> 3
        | "A", "Y"
        | "B", "Z"
        | "C", "X" -> 6
        | _ -> 0
        
    choiceScore + drawScore
    
let (=>>) op result =
    let result =
        match op, result with
        | "A", "X" -> 3
        | "B", "X" -> 1 
        | "C", "X" -> 2
        | "A", "Y" -> 3 + 1
        | "B", "Y" -> 3 + 2
        | "C", "Y" -> 3 + 3
        | "A", "Z" -> 6 + 2
        | "B", "Z" -> 6 + 3
        | "C", "Z" -> 6 + 1
        | _ -> 0
    result

let firstPart(data: string seq) =
    let r =
        data
        |> Seq.map(fun f -> f.Split(' '))
        |> Seq.map(fun f -> f[0] => f[1])
        |> Seq.sum
    r
    
let secondPart(data: string seq) =
    data
        |> Seq.map(fun f -> f.Split(' '))
        |> Seq.map(fun f -> f[0] =>> f[1])
        |> Seq.sum