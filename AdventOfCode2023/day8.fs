module AdventOfCode.AdventOfCode2023.day8
//
// open System.Numerics
// open System.Text.RegularExpressions
// open System
// open FSharp.Control
//
//
// let private getPathMap(line: string) =
//     let matches =
//         Regex.Matches(line, "\w{3}") |> Seq.toList
//         |> List.map(fun f -> f.Value)
//     
//     matches[0], (matches[1], matches[2])
//     
// let private getMovements(line: string) = line |> Seq.toList |> Seq.map(fun f -> if f = 'L' then 1 else 2)
//
// let mutable destMap: Map<string,(string * string)> = Map.empty
// let mutable movesMap: Map<int, int> = Map.empty
//
// let private moveThroughMap  (stepsNumber: int64) (currentPlace: string) (move: int) =
//     let c = destMap |> Map.find(currentPlace)
//     
//     let newCurrentPlace =
//             if move = 1 then (c |> fst)
//             else (c |> snd)
//     
//     newCurrentPlace
//     
// let rec private proceed () =
//     let r =
//         Seq.initInfinite(fun index -> 
//             
//             )
//     
//     let res =
//         states
//         |> Seq.takeWhile(fun f ->
//             0 |> ignore
//             (f |> snd) <> "ZZZ")
//         |> Seq.tryLast
//         
//     
//     
//     match res with
//     | Some r ->        
//         let index = (r |> fst) + 1L |> int
//         if (states |> Seq.length) <= index then
//             proceed moves (states |> Seq.last)
//         else 
//             let x = states |> Seq.item(index)
//             x
//     | None -> proceed moves (states |> Seq.last)
//     
// let firstPart(ds: string seq) =
//     let data = ds |> Seq.toList
//     let endSeedLine = (data |> Seq.findIndex(fun s -> s = String.Empty))
//     let moves =
//         data[0..endSeedLine-1]
//         |> Seq.map getMovements
//         |> Seq.concat
//         |> Seq.indexed
//         |> Map.ofSeq
//         
//     let path =
//         data[endSeedLine+1..data.Length-1]
//         |> Seq.map getPathMap
//         |> Map.ofSeq
//     destMap <- path
//     movesMap <- moves
//     
//     let res = proceed()
//     
//     res |> fst
//     
//     
// let secondPart(data: string seq) = ()