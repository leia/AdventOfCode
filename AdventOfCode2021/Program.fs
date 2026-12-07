// Learn more about F# at http://docs.microsoft.com/dotnet/fsharp

open System
open System.IO
open AdventOfCode.AdventOfCode2021


[<EntryPoint>]
let main argv =
//    let test = [199; 200; 208; 210; 200; 207; 240; 269; 260; 263]
//    let n = First.readFile |> Array.toList
//    let firstResult = windowsOfThree n
    //let scRes = getDirectionsSecond()
    let result = Fourteenth.part2
    printfn "result: %A" result
    0 // return an integer exit code
    
