module AdventOfCode.AdventOfCode2021.Thirteenth

open System
open System.IO

let readFile() =
    File.ReadAllLines("../../../input13") |> Array.toList
    
let getCoordinates(lines: string seq) =
    lines
    |> Seq.filter(fun s -> (s.StartsWith("fold") |> not) && (s |> String.IsNullOrEmpty |> not))
    |> Seq.map(fun s -> s.Split(","))
    |> Seq.map(fun s -> s |> Seq.head |> int, s |> Seq.last |> int)
    
let getInstructions(lines: string seq) =
    let s =
        lines
        |> Seq.where(fun f -> f.StartsWith("fold"))
    let c = s |> Seq.map(fun f -> f.Replace("fold along ", String.Empty).Split("=")) 
    c |> Seq.map(fun x -> x |> Seq.head, x |> Seq.last |> int)
    
let visiblePoints() =
    let lines = readFile()
    let coords = lines |> getCoordinates
    let instructions = lines |> getInstructions |> Seq.head
    let xLength = coords |> Seq.maxBy fst |> fst
    let yLenght = coords |> Seq.maxBy snd |> snd
    
    let bgList, fgList =
        match instructions with
        | "y", y ->
            let topList = coords |> Seq.where(fun f -> snd f < y)
            let bottomList = coords |> Seq.where(fun f -> snd f > y)
            
            topList, bottomList |> Seq.map(fun (xn, yn) -> xn, abs (yLenght-yn))
        | "x", x ->
            let leftList = coords |> Seq.where(fun f -> fst f < x)
            let rightList = coords |> Seq.where(fun f -> fst f > x) 
            
            leftList, rightList |> Seq.map(fun (xn, yn) -> abs (xLength-xn), yn)
  
    let folded = Set.union (bgList |> Set.ofSeq) (fgList |> Set.ofSeq) |> Set.toSeq
    let intLength = folded |> Seq.length
    
    intLength

let foldFn (coords: (int*int) seq) (instruction: string*int) =    
    let xLength = coords |> Seq.maxBy fst |> fst
    let yLenght = coords |> Seq.maxBy snd |> snd
    
    let bgList, fgList =
        match instruction with
        | "y", y ->
            let topList = coords |> Seq.where(fun f -> snd f < y)
            let bottomList = coords |> Seq.where(fun f -> snd f > y)
            
            topList, bottomList |> Seq.map(fun (xn, yn) -> xn, abs (yLenght-yn))
        | "x", x ->
            let leftList = coords |> Seq.where(fun f -> fst f < x)
            let rightList = coords |> Seq.where(fun f -> fst f > x) 
            
            leftList, rightList |> Seq.map(fun (xn, yn) -> abs (xLength-xn), yn)  
    
    let folded = Set.union (bgList |> Set.ofSeq) (fgList |> Set.ofSeq) |> Set.toSeq
    
    folded

let print (grid: seq<int * int>) = 
    let maxX = 
        grid
        |> Seq.maxBy fst |> fst
    let maxY = 
        grid
        |> Seq.maxBy snd |> snd

    [
        for y = 0 to maxY do
        [
            for x = 0 to maxX do
                if grid |> Seq.contains (x, y) then
                    "#"
                else
                    "."
        ]
    ]
    |> Seq.map (fun row -> row |> String.Concat)
    |> fun rows -> String.Join(Environment.NewLine, rows)
    
let eightDigits() =
    let lines = readFile()
    let coords = lines |> getCoordinates
    let instructions = lines |> getInstructions 
    
    let s =
        instructions
        |> Seq.fold foldFn (coords)
    s |> print