module AdventOfCode.AdventOfCode2022.day10


let pixels = ResizeArray<string>()
let private drawPixel spritePosition i =
        if (spritePosition |> Seq.contains i) then pixels.Add("#") else pixels.Add(".")

let private processLine (state: int * int * seq<int> * ResizeArray<int>) (line: string) =
    let index, value, strongIndices, result = state
    let crtIndex = index - 40 * (index/40) //81-40*(index/40)
    
    drawPixel [value-1..value+1] (crtIndex-1)
    if (strongIndices |> Seq.contains index) then result.Add(index*value)
    
    let ni, nv =
        if line.StartsWith("noop") then
            index+1, value
        else
            let i = line.Split(" ") |> Seq.last |> int
            if (strongIndices |> Seq.contains (index+1)) then result.Add((index+1)*(value))
            drawPixel [value-1..value+1] (crtIndex)
            
            index+2, value+i
        
    ni, nv, strongIndices, result
    
let firstPart(data: string seq) =
    let c = ResizeArray<int>()
    c.Add(1)
    let noops =
        data
        |> Seq.where(fun s -> s.StartsWith("noop"))
        |> Seq.length
    let max = (((data |> Seq.length) - noops) * 2) + noops
    
    let strongIndices =
        let indices = ResizeArray<int>()
        indices.Add(20)
        
        while ((indices |> Seq.last)+40 < max) do
            let li = (indices |> Seq.last)
            indices.Add(li+40)
        indices
    let r = ResizeArray<int>()
    
    let _ =
        data
        |> Seq.fold processLine (1 ,1, strongIndices, r)
        
    let sum = r |> Seq.sum
    
    let p =
        pixels
        |> Seq.splitInto(6)
        |> Seq.map(fun s -> s |> Seq.fold (+) "")
        |> Seq.toArray
    p
    
let secondPart(data: string seq) = ()