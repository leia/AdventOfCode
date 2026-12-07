module AdventOfCode.AdventOfCode2022.day9

open System

type Move =
    | Down of int
    | Up of int
    | Right of int
    | Left of int

let private toCommand (line: string) =
    let a = line.Split(" ")
    let s, i = a[0], (a[1] |> int)
    if s = "U" then
        Up i
    else if s = "D" then
        Down i
    else if s = "R" then
        Right i
    else Left i
  
let tmoves = ResizeArray<int * int>()
    
let private getMove (coordinates: ResizeArray<int * int>) (move: Move) =
    let row, col = coordinates |> Seq.last    
    let n =
        match move with
        | Up u ->
            let range =
                [row+1..(row+u)]
                |> Seq.map(fun f -> f, col)
            
            range
            |> Seq.iter(fun (hr,hc) ->
                let tr, tc = tmoves |> Seq.last
                let r, c = Math.Abs(hr-tr), Math.Abs(hc-tc)
                if r > 1 || c > 1 then
                    if hr <> tr  && hc <> tc then
                        tmoves.Add(hr-1, hc)    
                    else
                        let nr = if r > 1 then tr+1 else tr
                        let nc = if c > 1 then tc+1 else tc
                        tmoves.Add(nr, nc)
                )
            range
        | Down d ->
            let range =
                [row-d..(row-1)]
                |> Seq.map(fun f -> f, col)
                |> Seq.rev
            range
            |> Seq.iter(fun (hr,hc) ->
                let tr, tc = tmoves |> Seq.last
                let r, c = Math.Abs(hr-tr), Math.Abs(hc-tc)
                if r > 1 || c > 1 then
                    if hr <> tr  && hc <> tc then
                        tmoves.Add(hr+1, hc)    
                    else
                        let nr = if r > 1 then tr-1 else tr
                        let nc = if c > 1 then tc+1 else tc
                        tmoves.Add(nr, nc)
            )
            range
        | Right r ->
            let range =
                [col+1..col+r]
                |> Seq.map(fun f -> row, f)
            range
            |> Seq.iter(fun (hr,hc) ->
                let tr, tc = tmoves |> Seq.last
                let r, c = Math.Abs(hr-tr), Math.Abs(hc-tc)
                if r > 1 || c > 1 then
                    if hr <> tr  && hc <> tc then
                        tmoves.Add(hr, hc-1)    
                    else 
                        let nr = if r > 1 then tr+1 else tr
                        let nc = if c > 1 then tc+1 else tc
                        tmoves.Add(nr, nc)
                )
            range
        | Left l ->
            let range =
                [col-l..col-1]
                |> Seq.map(fun f -> row, f)
                |> Seq.rev
            range
            |> Seq.iter(fun (hr,hc) ->
                let tr, tc = tmoves |> Seq.last
                let r, c = Math.Abs(hr-tr), Math.Abs(hc-tc)
                if r > 1 || c > 1 then
                    if hr <> tr  && hc <> tc  then
                        tmoves.Add(hr, hc+1)    
                    else                     
                        let nr = if r > 1 then tr+1 else tr
                        let nc = if c > 1 then tc-1 else tc
                        tmoves.Add(nr, nc)
                    )
            range
    coordinates.AddRange(n)
    coordinates




let firstPart(data: string seq) =
    let commands =
        data
        |> Seq.map toCommand
        
    let visitedByHead = ResizeArray<int * int>()
    visitedByHead.Add(0,0)
    tmoves.Add(0,0)
    commands
    |> Seq.fold getMove visitedByHead
    |> ignore
    
    tmoves |> Seq.distinct |> Seq.length

let secondPart(data: string seq) = ()