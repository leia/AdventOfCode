module AdventOfCode.AdventOfCode2021.Sixth

open System.IO
open System

let readFile() =
    let items = File.ReadAllText("../../../input6")
    items.Split(",") |> Seq.map int


// projit aktualni stav
// snizit vsechny cisla o 1
// pri kazde 0 vlozit novou 8 do pole vedle

let getSwarmSize (swarm:int seq) days =
    let fishByDay = [0..8] |> Seq.map(fun d -> swarm |> Seq.filter(fun f -> f = d) |> Seq.length |> bigint) |> Seq.toArray 
    for i in [0 .. days-1] do
        fishByDay.[(i + 7) % 9] <- fishByDay.[(i + 7) % 9] + fishByDay.[i % 9]
    Seq.sum(fishByDay)
    
let partTwo() =
    let initSwarm = readFile() 
    getSwarmSize initSwarm 256
    