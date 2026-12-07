module AdventOfCode.AdventOfCode2021.Ninth

open System.IO

let readFile() =
    let lines = File.ReadAllLines("../../../input9") |> Array.toList
    let parsed =
        lines
        |> Seq.map(fun f ->
            f |> Seq.toList |> Seq.map string |> Seq.map int |> Seq.toList)
        |> Seq.toList
    parsed
   
let isMin (number: int) (neighbors: int seq) =
    let m = neighbors |> Seq.min
    number < m
    
//vezmu si vsechny okolni
//odstranim -1
//pokud je minimum, oznacim vsechny jako -1 (zpracovane)
//pokud narazim na -1, jdu dal    
let getLocalMins() =
    let data = readFile()
    let yl = data.Length-1 
    let xl = data.Head.Length-1
    
    let getRelevantNeighbors xi yi =
        let result = ResizeArray<int>(4)
        if yi+1 <= yl then
            result.Add(data.[yi+1].[xi])
        if yi-1 >= 0 then
            result.Add(data.[yi-1].[xi])
        if xi+1 <= xl then
            result.Add(data.[yi].[xi+1])
        if xi-1 >= 0 then
            result.Add(data.[yi].[xi-1])
        result.ToArray()
        
    data
    |> Seq.mapi(fun y line ->
        line
        |> Seq.mapi(fun x number ->
            let n = (getRelevantNeighbors x y )
            let isM = isMin number n
            number, isM
            )
            |> Seq.filter(fun (_, b) -> b = true)
            |> Seq.map fst
        )
    |> Seq.concat
    |> Seq.map(fun f -> f+1)
    |> Seq.sum
    