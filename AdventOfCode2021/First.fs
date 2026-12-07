module AdventOfCode.AdventOfCode2021.First

open System.IO

let getIncreases (numbers: int list) =
    let decide xs ys =
        //printfn "%i, %i" xs ys
        if xs < ys then 1 else 0
        
    let length = numbers.Length
    let r =
        numbers
        |> List.mapi(fun i x ->
            let next = if (i+1 <= length-1) then (numbers.[i+1]) else 0
            decide x next
            )
        |> List.sum
    r
    
let windowsOfThree (numbers: int list) =
    let length = numbers.Length
    numbers
    |> List.mapi(fun i x ->
        match i+1 <= length-1 && i+2 <= length-1 with
        | false -> 0 
        | true ->
            let second = numbers.[i+1]
            let third = numbers.[i+2]
            x+second+third
        )
    |> getIncreases
    
let readFile =
    File.ReadAllLines("../../../input1") |> Array.map(fun f -> f |> int)