module AdventOfCode2025.Day01

let private processInput (input: string seq) =
    let processLine (line: string) =
        let number = line[1..] |> int
        if line.StartsWith "L" then -number else number
        
    input |> Seq.map processLine
    
let private countFirst (acc: int) x =
    let r = acc + x 
    let res =
        if r < 0 then 100 + r else if r > 100 then r - 100 else r
    res

let firstPart(input: string seq) =
    let numbers =
        input
        |> processInput
        |> Seq.scan countFirst 50
        
    let res =
        numbers
        |> Seq.where( fun x -> x = 0 || x % 100 = 0)
        |> Seq.length
    res
    
let private count (oldPos, totalCrossings) x =
    let newPos = oldPos + x
    
    let wrappedPos = 
        let pos = newPos % 100
        if pos < 0 then pos + 100 else pos
   
    let crossings =
        if x = 0 then
            if oldPos = 0 then 1 else 0
        else
            let step = if x > 0 then 1 else -1
            
            seq { oldPos + step .. step .. newPos }
            |> Seq.map (fun pos -> ((pos % 100) + 100) % 100)
            |> Seq.filter (fun wrapped -> wrapped = 0)
            |> Seq.length
    
    (wrappedPos, totalCrossings + crossings)

let secondPart(input: string seq) =
    let numbers =
        input
        |> processInput
        |> Seq.scan count (50, 0)
        
    let (_, totalCrossings) = numbers |> Seq.last
    totalCrossings