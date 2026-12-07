module AdventOfCode.AdventOfCode2021.Third

open System
open System.IO
open System.Text


let readFile() =
    File.ReadAllLines("../../../input3") |> Array.toList |> List.map(fun f -> f |> Seq.toList)

let getMostProminentBit i (l: char list list) =
    let values =
        l
        |> List.map(fun f -> f.[i] )
        |> List.countBy id
    match snd values.[0] = snd values.[1] with
    | true ->
        '1'
    | false ->
        values
        |> List.maxBy snd
        |> fst

let getLeastProminentBit i (l: char list list) =
    let values =
        l
        |> List.map(fun f -> f.[i] )
        |> List.countBy id
    match snd values.[0] = snd values.[1] with
    | true ->
        '0'
    | false ->
        values
        |> List.minBy snd
        |> fst
        
    
let getReadings() =
    let readings = readFile()
    let length = readings.[1].Length
    let theMost =
        [0..(length-1)]
        |> List.map(fun i ->
            readings |> getMostProminentBit i
        )
    let theLeast = theMost |> List.map(fun f -> if f = '0' then '1' else '0') |> String.Concat
    let theMostInt = Convert.ToInt32(theMost |> String.Concat, 2)
    let theLeastInt = Convert.ToInt32(theLeast, 2)
    theLeastInt * theMostInt

let foldOxygen (acc: char list list) (i: int)  =
    match acc.Length = 1 with
    | true -> acc
    | false ->
        let ch = getMostProminentBit i acc
        acc
        |> List.filter(fun f -> f.[i] = ch)

let foldScrub (acc: char list list) (i: int)  =
    match acc.Length = 1 with
    | true -> acc
    | false ->
        let ch = getLeastProminentBit i acc
        acc
        |> List.filter(fun f -> f.[i] = ch)
    
//zjistit leading char na indexu
//odstranit ty, co ho nemaji
//ostatni postupuji do dalsiho kola pro index + 1
let getOxygen() =
    let readings = readFile()
    let length = readings.[1].Length
    let oxygen =
        [0..(length-1)]
        |> List.fold foldOxygen readings
        |> List.map String.Concat
        |> List.head
    
    let scrub =
        [0..(length-1)]
        |> List.fold foldScrub readings
        |> List.map String.Concat
        |> List.head
        
    let oi = Convert.ToInt32(oxygen, 2)
    let os = Convert.ToInt32(scrub, 2)
    oi * os