module AdventOfCode2026.Day02

open System

let getColorIndex (s: string) =
   match s with
   | "r" -> 1
   | "o" -> 2
   | "y" -> 3
   | "g" -> 4
   | "b" -> 5
   | "v" -> 6
   | _ -> 0
   
let processInput (input: string seq) =
    let r =
        input
        |> Seq.map (fun s ->
            s.ToCharArray()
            |> Array.map string)
        |> Seq.concat
        |> Seq.map getColorIndex
    r

let distance (fromColor: int) (toColor: int) =
    let res =
        if toColor = fromColor then 6
        else if fromColor > toColor then 6 - fromColor + toColor
        else Math.Abs(toColor - fromColor) 
    res
    
let nextStep (sum: int) (currentPosition: int) (instruction: int) =
    let newSum = distance currentPosition instruction  
    newSum+sum

let totalDistace (steps: int seq) =
    let res =
        steps
        |> Seq.fold (fun (sum, currentPosition) instruction ->
            let newSum = nextStep sum currentPosition instruction
            (newSum, instruction)) (0, 1)
    fst res

let firstPart (input: string seq) =
    let steps = processInput input
    let res = steps |> totalDistace
    res

let secondPart (input: string seq) =
    let res =
        processInput input
        |> Seq.sortByDescending (distance 1)
        |> totalDistace
    res
    
