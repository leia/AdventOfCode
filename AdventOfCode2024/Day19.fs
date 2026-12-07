module AdventOfCode.AdventOfCode2024.Day19

open System

let parseInput (input: string seq) =
    let availablePatterns = (input |> Seq.head).Split(", ")
    let wantedPatterns = input |> Seq.skip 2 |> Seq.toList
    availablePatterns, wantedPatterns

let getSplits (str:string) =    
    let rec splits (s: string) =
       [
           if s.Length <= 1 then yield s
           else
               let c = s[0] |> string
               for rest in (splits(s.Remove(0, 1))) do
                   yield c + rest
                   yield c + " " + rest
        ]
       
    let res = splits str |> List.map(fun f -> f.Split(" "))
    res
    
// let rec splits (str: char array) =
//        [
//            if str.Length <= 1 then yield str
//            else
//                let c = str[0] 
//                for rest in (splits(str |> Array.tail)) do
//                    yield [|c|]
//                    yield rest
//                    yield Array.append [|c|]  rest
//                    //yield c + " " + rest
//         ]
//        
//     let res = splits (str |> Seq.toArray) |> List.map(fun f -> f |> Array.map string ) //|> List.map(fun f -> f.Split(" "))
//     Console.WriteLine(res)
//     res

let firstPart(input: string seq) =
    let available, wanted = parseInput input
    let map = available |> Array.indexed |> Array.map(fun (i, s) -> s, i) |> Map.ofArray
    let splits =
        wanted
        |> List.map getSplits
        |> List.mapi(fun i f ->
            Console.WriteLine(i)
            f |> List.map(fun s -> s |> Array.forall(fun x -> map.ContainsKey x)))
        |> List.map(fun f -> f |> List.contains true)
        |> List.where(fun f -> f = true)
        |> List.length
    
    splits
    
let secondPart(input: string seq) =
    let available, wanted = parseInput input
    let map = available |> Array.indexed |> Array.map(fun (i, s) -> s, i) |> Map.ofArray
    let splits =
        wanted
        |> List.map getSplits
        |> List.map(fun f -> f |> List.map(fun s -> s |> Array.forall(fun x -> map.ContainsKey x)))
        |> List.where(fun f -> f |> List.contains true)
        |> List.map(fun f -> f |> List.length)
        |> List.sum
    splits