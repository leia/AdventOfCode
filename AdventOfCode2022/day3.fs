module AdventOfCode.AdventOfCode2022.day3

let private processSet data =
    Set.intersectMany data 
    |> Set.toSeq
    
let private priorities = seq {'A'..'Z'} |> Seq.append{'a'..'z'}

let private evaluate sets =
    sets
    |> Seq.concat
    |> Seq.map(fun f -> (priorities |> Seq.indexed |> Seq.find(fun (_, k) -> k = f) |> fst)+1)
    |> Seq.sum
    
let firstPart(data: string seq) =
    data
    |> Seq.map(fun line ->
        let h = line.Length/2
        let chars = line.ToCharArray()
        [(Set.ofArray (chars[0..h-1])); (Set.ofArray chars[h..line.Length-1])] |> processSet
    )
    |> evaluate
    
let secondPart(data: string seq) =
    data
    |> Seq.map(fun l -> l.ToCharArray() |> Set.ofArray)
    |> Seq.splitInto ((data |> Seq.length)/3)
    |> Seq.map processSet
    |> evaluate