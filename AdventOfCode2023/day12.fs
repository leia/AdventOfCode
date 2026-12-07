module AdventOfCode.AdventOfCode2023.day12
open System.Text.RegularExpressions
open System
open AdventOfCode.Helpers

let private parseLine(line: string) =
    let split = line.Split(" ")
    let groups = split[1].Split(",") |> Seq.map int
    split[0], groups
    
let private constructRegex(repetitions: int seq) =
    let start = "^[^#]*"
    let endR = "*$"
    
    let middle =
        repetitions
        |> Seq.mapi(fun i rep ->
            if i = (repetitions |> Seq.length)-1 then $"(#{{{rep}}})[^#]"
            else $"(#{{{rep}}})[^#]+")
        |> Seq.fold(+) ""
        
    start+middle+endR

let private check(input: string, rules: int seq) =
    let regex = rules |> constructRegex |> Regex
    let unknowns = input |> Seq.toList |> Seq.indexed |> Seq.where(fun (_, f) -> f = '?') |> Seq.length
    let known = rules |> Seq.sum
    
    let folder (count: int, result: string, op: string list) (s: char) =
        let s, c =
            if s = '?' then op[count], count+1
            
            else (s |> string), count
        
        c, result+s, op
    
    let options =
        Math.getPermsWithRep unknowns ["#";"."]
        |> Seq.where(fun s -> (s |> List.where(fun f -> f = "#") |> List.length) = known)
        |> Seq.map(fun op ->
            let _, r, _ =
                input
                |> Seq.fold folder (0, "", op)
            r
            )
        |> Seq.where(fun s -> regex.IsMatch s)
        |> Seq.length
    
    options
    

let firstPart(data: string seq) =
    let parsedLines = data |> Seq.map parseLine |> Seq.map check 
    
    parsedLines |> Seq.sum
    
let private parseAndExpand(line: string) =
    let split = line.Split(" ")
    let groups = split[1].Split(",") |> Seq.map int
    
    let s =
        [1..5]
        |> Seq.map(fun _ -> split[0])
        |> Seq.concat
        |> String.Concat
        
    let g =
        [1..5]
        |> Seq.map(fun _ -> groups)
        |> Seq.concat
    s, g
    
let secondPart(data: string seq) =
    let parsedLines =
        data
        |> Seq.map parseAndExpand
        |> Seq.map check
        
    parsedLines |> Seq.sum