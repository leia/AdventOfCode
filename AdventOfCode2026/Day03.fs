module AdventOfCode2026.Day03

open System
open System.Collections.Generic
open System.Linq

let processInput (input: string seq) = 
    let res =
        input
        |> Seq.map (fun x ->
            x.ToCharArray()
            |> Array.map string
            |> Array.indexed
            |> Array.where(fun (_, x) -> x = "#")
            |> Array.map fst)
        |> Seq.indexed
        |> Seq.collect (fun (y, xs) -> xs |> Array.map (fun x -> (x, y)))
    res

let squares (x: int, y: int) (maxSize: int) =
    let minSize = Math.Min(maxSize - x, maxSize - y)
    let res =
        [|1..minSize|]
        |> Array.map(fun i -> [|(x,y);(x+i,y);(x,y+i);(x+i,y+i)|])
    res
    
let rotatedSquares (x: int, y: int) (maxSize: int) =
    seq { 
        for a in [|1..maxSize-x|] do
            let limit = Math.Min(x, maxSize-y-a)
            for b in [|1..limit|] do
                 yield [|(x,y);(x+a,y+b);(x+a-b,y+b+a);(x-b,y+a)|]
    }
 
let areTreesInSquare (square: (int*int) seq) (treesCoords: HashSet<(int*int)>) =
    let res =
        square
        |> Seq.forall (fun corner -> treesCoords.Contains corner)
    res
    
let firstPart (input: string seq) =
    let treesCoords = input |> processInput
    let maxSize = input.First().Length - 1
    let res =
        let coordsSet = new HashSet<(int*int)>(treesCoords)
        treesCoords
        |> Seq.collect(fun coords -> squares coords maxSize)
        |> Seq.where(fun square -> areTreesInSquare square coordsSet)
        |> Seq.length
    res

let secondPart (input: string seq) =
    let treesCoords =
        input
        |> processInput        
    let maxSize = input.First().Length - 1
    let normalSquares =
        treesCoords
        |> Seq.collect(fun coords -> squares coords maxSize)
    let rotatedSquares =
        treesCoords
        |> Seq.collect(fun coords -> rotatedSquares coords maxSize)
        
    let coordsSet = new HashSet<(int*int)>(treesCoords)
    let res =
        Seq.append normalSquares rotatedSquares        
        |> Seq.where(fun square -> areTreesInSquare square coordsSet)
        |> Seq.length        
    res
