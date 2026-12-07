module AdventOfCode.AdventOfCode2022.day8

open System
let prepareData(data: string seq) =
    data
    |> Seq.map(fun f -> f.ToCharArray() |> Array.map(fun ch -> ch |> string |> int))
    |> Seq.toArray

let processTree (state: (int * bool[])[,]) (line: int * int[]) =
    let rowIndex, row = line
    
    row
    |> Seq.iteri(fun colIndex item ->        
        let orig, processed = state[rowIndex,colIndex]
        
        if (processed |> Seq.length) = 0 then
            let eval = ResizeArray<bool>()
            let column = state[*,colIndex] |> Array.map fst
            let left = row[..colIndex-1]
            let right = row[colIndex+1..] 
            let up = column[..rowIndex-1]
            let down = column[rowIndex+1..]
            let r =
                [left; right; up; down]
                |> Seq.map(fun f -> f |> Seq.where(fun f -> f >= item) |> Seq.length = 0)
                |> Seq.fold (||) false
            eval.Add(r)
            state[rowIndex,colIndex] <- orig, eval.ToArray() 
    )

    state

let firstPart(data: string seq) =
    let ci = (data |> Seq.length)
    let ri = (data |> Seq.head).Length
    let parsedData =
        data
        |> prepareData
        
    let initState = parsedData |> Array.map(fun f -> f |> Array.map(fun t -> t, Array.empty))    
    let mutable initState2d = Array2D.init ri ci (fun i j -> initState[i][j])
    
    let r =
        parsedData
        |> Array.indexed
        |> Array.fold processTree initState2d
        |> Array2D.map(fun f -> f |> snd |> Seq.head)
        |> Seq.cast<bool>
        |> Seq.where(fun f -> f = true)
        |> Seq.length
    
    r

let secondPart(data: string seq) = ()