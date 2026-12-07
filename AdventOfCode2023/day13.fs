module AdventOfCode.AdventOfCode2023.day13
open System

let private getCount(chunk: string array) =
    let getCenter (data: string array) =
        let center =
            data
            |> Array.indexed
            |> Array.pairwise
            |> Array.tryFind(fun (a, b) ->
                (snd a) = (snd b)
                )
            |> Option.map(fun (a, b) -> (fst a), (fst b))
        
        match center with
        | Some (s, e) ->
            let res =
                [1..s] |> List.takeWhile(fun i ->  (s-i >=0 && e+i <= data.Length-1) && data[s-i] = data.[e+i])
                |> List.length
            res, s
        | None -> 0, 0
    
    let vertical =
        chunk
        |> Array.map(fun f -> f |> Seq.toArray |> Array.map string)
        |> Array.transpose
        |> Array.map(fun f -> f |> Seq.fold(+) String.Empty)
        |> getCenter
        
    let horizontal = getCenter chunk
    
    (vertical |> snd)*2 + ((horizontal |> fst)+1)*100 //todo: fix this
    
let firstPart(data: string seq) =
    let dataArr = data |> Seq.toArray    
        
    let chunks =
        dataArr
        |> Array.indexed
        |> Array.where(fun (i, s) -> s = String.Empty)
        |> Array.map fst
        |> Array.rev
        |> Array.append [|dataArr.Length-1|]
        |> Array.rev
        |> Array.windowed 2
        |> Array.map(fun x -> dataArr[x[0]+1..x[1]-1])
        
    let res =
        chunks
        |> Array.map getCount
        |> Array.sum
        
    res
    
let secondPart(data: string seq) = ()