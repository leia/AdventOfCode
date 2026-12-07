module AdventOfCode.AdventOfCode2022.day5

open System
open System.Text.RegularExpressions

let private processData (data: string seq) =
    let separator = data |> Seq.indexed |> Seq.find(fun (i, f) -> f = "") |> fst
    let dataList = data |> Seq.toList
    let ist, instr = dataList[..separator-2], dataList[separator+1..]
    let istLength = (ist |> Seq.last |> String.length)+1
    let getInitState =
        ist
        |> Seq.map(fun l ->
            (l+" ").ToCharArray()
            |> Seq.splitInto (istLength/4)
            |> Seq.map(fun s -> s
                                |> Seq.distinct
                                |> Seq.map(fun ch -> if Char.IsLetter(ch) then ch |> string else String.Empty)
                                |> String.concat "" ))
        |> Seq.transpose
        |> Seq.map(fun f ->
            f
            |> Seq.where(fun s -> s <> String.Empty))            
        
    let getInstr =
        instr
        |> Seq.map(fun l ->
            l.Split(" ")
            |> Array.where(fun s -> [0..50] |> List.map string |> List.contains s)
            |> Array.map int
            )
        |> Seq.map(fun f -> f[0], f[1]-1, f[2]-1)
    getInitState, getInstr

let private processInstructions (state: seq<seq<string>>) (instr: int*int*int)  =
    let count, fr, t = instr
    let elements =
        state
        |> Seq.item fr
        |> Seq.take count
        //|> Seq.rev
        
    let s =
        state
        |> Seq.mapi(fun i l ->
            let a = l |> Seq.toList
            if i = fr then
                a[count..] |> Seq.ofList
            else if i = t then
                l |> Seq.append elements
            else
                l
            )
    s
    
    
let firstPart(data: string seq) =
    let initState, instructions = data |> processData
        
    let lastState =
        instructions
        |> Seq.fold processInstructions initState
        |> Seq.map(fun s -> s |> Seq.head)
        |> String.concat ""
        
    lastState
    
    
    
let secondPart(data: string seq) = () //it's the same code, the only difference is on line 41