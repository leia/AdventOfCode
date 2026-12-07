open System
open AdventOfCode
open AdventOfCode2025


[<EntryPoint>]
let main argv =
    let filename = "day07"
    
    let testFirst () =
        InputHandler.readTestFile filename 
        |> Day07.firstPart
        
    let testSecond () =
        InputHandler.readTestFile filename 
        |> Day07.secondPart
         
    let first () =
        InputHandler.readFile filename 
        |> Day07.firstPart 
        
    let second () =
        InputHandler.readFile filename 
        |> Day07.secondPart
       
    let stopWatch = System.Diagnostics.Stopwatch.StartNew()
    printfn "%A" (first())
    
    stopWatch.Stop()
    printfn "%f" stopWatch.Elapsed.TotalSeconds
    0 // return an integer exit code