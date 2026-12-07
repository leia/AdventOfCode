module AdventOfCode.AdventOfCode2023.day18

open System
open System.Collections.Generic


    
type Direction = Up | Down | Left | Right | Unspecified

module Direction =
    let toDirection (direction: string) =
        match direction with
        | "U" -> Up
        | "D" -> Down
        | "L" -> Left
        | "R" -> Right
        | _ -> Unspecified

let private getDirections(line: string) =
    let split = line.Split(' ')
    split[0] |> Direction.toDirection, (split[1] |> int)
    
let private folder  (path: (int* int*Direction) seq) (direction: Direction, value: int)=
    let lineIndex, index, _ = path |> Seq.last
    
    let newPath =
        match direction with
        | Up ->
            let sorted = [lineIndex-1; lineIndex-value] |> List.sort
            [sorted[0]..sorted[1]] |> Seq.map(fun f -> f, index, direction) |> Seq.rev
        | Down ->
            let sorted = [lineIndex+1; lineIndex+value] |> List.sort
            [sorted[0]..sorted[1]] |> Seq.map(fun f -> f, index, direction)
        | Left ->
            let sorted = [index-1; index-value] |> List.sort
            [sorted[0]..sorted[1]] |> Seq.map(fun f -> lineIndex, f, direction) |> Seq.rev
        | Right ->
            let sorted = [index+1; index+value] |> List.sort
            [sorted[0]..sorted[1]] |> Seq.map(fun f -> lineIndex, f, direction)
        
    Seq.append path newPath
    
let firstPart(data: string seq) =
    let dir =
        data
        |> Seq.map getDirections
        |> Seq.fold folder (Seq.singleton (1000,1000, Unspecified))
        |> Seq.toList
    
    let mutable path = List<(int*int)>()
    let rec check(line, column) = 
        if (dir |> Seq.exists(fun (l, i, _) -> l = line && i = column))  then
            ()//path.Add(line, column)
        else
            if (path.Contains(line, column)) then
                ()
            else
                path.Add(line, column)
                seq {(line+1, column); (line-1, column); (line, column+1); (line, column-1)}
                |> Seq.iter check
            
    let t = -1
    
    let getInside (line, column, dir) =
        if path |> Seq.contains (line, column) then
            ()
        else
            let li, i =
                match dir with
                | Up ->  line, column+t
                | Down -> line, column-t
                | Left -> line-t, column
                | Right -> line+t, column
                | Unspecified -> line, column
            check(li, i)
            
    dir |> Seq.toList |> List.iter getInside 
    
    let set1 = dir |> Seq.toList |> List.map(fun (l, c, _) -> l, c) |> Set.ofSeq
    let set2 = path |> Set.ofSeq
    let union = Set.union set1 set2
    union.Count
    
    
    // let lines, columns, _ =
    //     dir
    //     |> List.unzip3
    //     
    // let maxLine = lines |> List.max
    // let maxColumn = columns |> List.max
    // let minLine = lines |> List.min
    // let minColumn = columns |> List.min
    //
    // let res =
    //     [minLine..maxLine]
    //     |> List.map(fun line ->
    //         [minColumn..maxColumn]
    //         |> List.map(fun column ->
    //             if dir |> List.exists(fun (l, c, _) -> l = line && c = column) then
    //                 "#"
    //             else
    //                 "."
    //         )
    //         |> String.concat ""
    //     )
    //     |> Seq.iter(fun f -> printfn "%s" f)
    //     
    // res |> ignore
    // 0

let secondPart(data: string seq) = ()