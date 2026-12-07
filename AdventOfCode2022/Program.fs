
open AdventOfCode
open AdventOfCode.AdventOfCode2022

[<EntryPoint>]
let main argv =
    let filename = "day11"
    let first =
        InputHandler.readFile filename 
        |> day11.firstPart
    let second =
        InputHandler.readFile filename 
        |> day11.secondPart
    printfn "%A, %A" first second
    0 // return an integer exit code