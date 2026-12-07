module AdventOfCode.AdventOfCode2022.day1
    
let private getElvenCalories (data: string seq) =
    let indicesPairs =
        data
        |> Seq.indexed
        |> Seq.where(fun (i, f) -> f = "")
        |> Seq.map fst
        |> Seq.pairwise       
    
    let withFirst =
        indicesPairs
        |> Seq.append ([0,indicesPairs |> Seq.head |> fst])
        
    let r =
        withFirst
        |> Seq.map(fun (f, l) -> (data |> Seq.toArray)[f+1..l-1])
        |> Seq.map(fun f -> f |> Seq.toArray) 
        |> Seq.map(fun f -> f |> Seq.map(fun x -> x |> int))
        |> Seq.map(fun f -> f |> Seq.sum)    
    r
    
let firstPart(data: string seq) =
    data
    |> getElvenCalories
    |> Seq.max
    
let secondPart(data: string seq) =
    let sorted =
        data
        |> getElvenCalories
        |> Seq.sortDescending
        |> Seq.toArray
    
    let firstThreeSum =
        sorted[0..2]
        |> Seq.sum
        
    firstThreeSum
        