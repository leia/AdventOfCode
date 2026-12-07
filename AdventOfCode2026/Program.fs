open System
open AdventOfCode
open AdventOfCode2026


[<EntryPoint>]
let main argv =
    let filename = "day05"
    
    let testFirst () =
        InputHandler.readTestFile filename 
        |> Day05.firstPart
        
    let testSecond () =
        InputHandler.readTestFile filename 
        |> Day05.secondPart
         
    let first () =
        InputHandler.readFile filename 
        |> Day05.firstPart 
        
    let second () =
        InputHandler.readFile filename 
        |> Day05.secondPart
       
    let stopWatch = System.Diagnostics.Stopwatch.StartNew()
    printfn "%A" (testSecond())
    
    stopWatch.Stop()
    printfn "%f" stopWatch.Elapsed.TotalSeconds
    0 // return an integer exit code
