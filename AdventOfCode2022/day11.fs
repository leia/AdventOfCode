module AdventOfCode.AdventOfCode2022.day11

type Monkey = {
    name: int
    items: ResizeArray<int>
    itemsInspected: int
    throwToRules: int * int * int
    operationParts: string * string * string
}

let private operation number (n1, n2, op) =
    let getVal n = if n = "old" then number else (n |> int)
    let vals = [n1 |> getVal; n2 |> getVal]
    match op with
    | "+" -> vals |> Seq.fold(+) 0
    | "*" -> vals |> Seq.fold(*) 1

let private throwTo (number) (divBy, ifTrue, ifFalse: int): int =
     if (number % divBy = 0) then ifTrue else ifFalse 

let private getMonkey(name: int, info: string []): Monkey =
    let it = ((info |> Seq.find(fun s -> s.Contains("Starting"))).Split(": ") |> Seq.last).Split(", ") |> Seq.map int
    let itArray = ResizeArray<int>()
    itArray.AddRange it    
    let divBy = ((info |> Seq.find(fun s -> s.Contains("Test"))).Split(" ") |> Seq.last) |> int
    let t = ((info |> Seq.find(fun s -> s.Contains("true"))).Split(" ") |> Seq.last) |> int
    let f = ((info |> Seq.find(fun s -> s.Contains("false"))).Split(" ") |> Seq.last) |> int
    let opLine = ((info |> Seq.find(fun s -> s.Contains("Operation"))).Split(" = ") |> Seq.last).Split(" ")
    
    {
      name = name
      items = itArray 
      itemsInspected = 0
      throwToRules = divBy, t, f
      operationParts = opLine[0], opLine[2], opLine[1] 
    }
    
let private proceedTurn (monkeys: Monkey seq) (m: Monkey) =
    m.items
    |> Seq.iter(fun wl ->
        let nwl = (operation wl m.operationParts)  / 3
        let tt = throwTo nwl m.throwToRules
        monkeys |> Seq.iter(fun f -> if f.name = tt then f.items.Add(nwl))
        )
    m.items.Clear()
    let currentM = {m with itemsInspected = m.itemsInspected+1}
    
    monkeys

let firstPart(data: string seq) =
    let monkeys =
        data
        |> Seq.chunkBySize(7)
        |> Seq.indexed
        |> Seq.map getMonkey
    
    let nm = monkeys
    let stages =
        [1..20]
        |> Seq.map(fun _ ->
            monkeys
            |> Seq.fold proceedTurn nm
            )
    
    // let res =
    //     stages
    //     |> Seq.last
    //     |> Seq.sortByDescending(fun m -> m.itemsInspected)
    //     |> Seq.take 2
    //     |> Seq.map(fun m -> m.itemsInspected)
    //     |> Seq.fold(*) 1
    0

let secondPart(data: string seq) = ()

