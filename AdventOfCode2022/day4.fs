module AdventOfCode.AdventOfCode2022.day4

let private prepareData (data: string seq) =
    data
    |> Seq.map(fun line ->
        let sections = line.Split(',') 
        sections//[2-4; 6-8]
        |> Array.map(fun s ->
            let r = s.Split('-') |> Array.map(fun i -> int i)
            r |> Array.head, r |> Array.last
            )
    )

let private isSubset(a: int*int) (b: int* int) =
    fst a - fst b <= 0 && snd a - snd b >= 0
    || (fst b - fst a <= 0 && snd b - snd a  >= 0)
    
let private isOverlapping(a: int*int) (b: int* int) =
    (fst a <= snd b) && (fst b <= snd a)    
    
let firstPart(data: string seq) = 
    let r =
        data
        |> prepareData
        |> Seq.where(fun f ->
            isSubset (f |> Array.head) (f |> Array.last) 
        )
        |> Seq.length
    r

let secondPart(data: string seq) = 
    let r =
        data
        |> prepareData
        |> Seq.where(fun f ->
            isOverlapping (f |> Array.head) (f |> Array.last) 
        )
        |> Seq.length
    r