module AdventOfCode.AdventOfCode2021.Fifth

open System.IO

type Line = {
    startX: int
    startY: int
    endX: int
    endY: int
}

let pointFromString (points: string list) =
    let start, e = points.Head, points.[1]
    let parse (str: string)=
        let p = str.Trim()
        p.Split(",") |> Array.map(fun f -> f |> int)
        
    let sc, ec = start |> parse, e |> parse
    { startX = sc.[0]; startY = sc.[1]; endX = ec.[0]; endY = ec.[1] }
        

let readFile() =
    let lines = File.ReadAllLines("../../../input5") |> Array.toList
    let parsed =
        lines
        |> List.map(fun line -> line.Split("->") |> Array.toList)
        |> List.map pointFromString
    parsed

let isInteresting(line: Line) =
    (line.startX = line.endX) //vertical
    || (line.startY = line.endY) //horizontal
    || (abs (line.startX - line.endX) = abs (line.startY - line.endY)) //45 degrees
       
let getLinePoints(line: Line) =    
    let result =
        if line.startX = line.endX then
            let ordered = [line.startY; line.endY] |> List.sort
            seq {for a in [ordered.[0]..ordered.[1]] do yield $"{line.startX}-{a}"}
        elif line.startY = line.endY then
            let ordered = [line.startX; line.endX] |> List.sort
            seq {for a in [ordered.[0]..ordered.[1]] do yield $"{a}-{line.startY}"}
        else
            let xs =
                match line.startX < line.endX with
                | true -> seq {for a in [line.startX..line.endX] do yield a}
                | false -> seq {for a in [line.endX..line.startX] do yield a} |> Seq.rev
            let ys =
                match line.startY < line.endY with
                | true -> seq {for a in [line.startY..line.endY] do yield a}
                | false -> seq {for a in [line.endY..line.startY] do yield a} |> Seq.rev
            Seq.map2(fun x y -> $"{x}-{y}") xs ys
    result 

let getPoints() =
    let allPoint = readFile()
    
    let filtered =
        allPoint
        |> List.where isInteresting
        
    let points =
        filtered
        |> Seq.map(fun line -> line |> getLinePoints)
        |> Seq.concat
        |> Seq.sort
        |> List.ofSeq
    //5,5 -> 8,2  7-3
    //6,4 -> 2,0  5-3
    let result =
        points
        |> Seq.countBy id
        |> Seq.where(fun f -> snd f > 1)
        |> List.ofSeq
        |> List.length
    result 