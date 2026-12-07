module AdventOfCode.AdventOfCode2021.Tenth

open System
open System.IO

let readFile() =
    let lines =
        File.ReadAllLines("../../../input10")
//        |> Seq.map Seq.toList
//        |> Seq.map(fun f -> f |> Seq.map string)
    lines
    
open System                           

let characters = [('(',')', 3); ('[',']', 573); ('{','}', 11973); ('<','>', 251373)]
let getAutocompletionScore charStack:uint64 = 
    charStack |> List.fold (fun score c -> 
        score * 5UL  + uint64 (characters |> List.findIndex (fun (o, _, _) -> o = c)) + 1UL) 0UL
let rec getScores line charStack:int*uint64 =
    match line with
    |[] -> (0, getAutocompletionScore charStack)
    |character::tail ->
          if characters |> List.exists (fun (o, _, _) -> character = o) then getScores tail (character::charStack)
          elif characters |> List.exists (fun (o, c, _) -> (o, c) = (charStack.[0], character)) then getScores tail (charStack.[1..])
          else (characters |> List.fold (fun fs (_, c, s) -> if character = c then s else fs) 0), 0UL
        
let getSyntaxErrorScore() = 
    let inputLines = readFile() |> Seq.toList
    let scores = inputLines |> List.map (fun line -> getScores (line |> Seq.toList) [])
    let errorScore = scores |> List.sumBy(fst)
    let completionScores = scores |> List.filter (fun (_, s2) -> s2 <> 0UL) |> List.map (snd) |> List.sort
    printfn "syntax error score: %i" errorScore
    printfn "median auto completion score: %i" completionScores.[completionScores.Length / 2]
    0