module AdventOfCode2026.Day04


let getGroups (p: int) (barcode: string) =
    let groups =
        barcode
        |> Seq.indexed
        |> Seq.groupBy(fun (i, _) -> i % p )
        |> Seq.map (fun (_, pairs) -> pairs |> Seq.map snd |> Seq.where (fun c -> c <> '?'))
    groups
    
let canPrint (groups: char seq seq) =
    let canPrint =
        groups
        |> Seq.map(fun f -> f |> Seq.distinct)
        |> Seq.forall(fun f -> f |> Seq.length <= 1)        
    canPrint
    
let fewestParts (barcode: string) =
    [1..barcode.Length]
    |> Seq.find(fun p -> getGroups p barcode |> canPrint)

let firstPart (input: string seq) =
    let res =
        input
        |> Seq.map fewestParts
        |> Seq.sum
    res

let secondPart (input: string seq) =
    let str = input |> Seq.concat |> Seq.map string |> String.concat ""
    let res = str |> fewestParts
    res
