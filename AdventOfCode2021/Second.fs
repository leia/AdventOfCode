module AdventOfCode.AdventOfCode2021.Second

open System.IO

//type Command = 
//    | Forward of int
//    | Down of int
//    | Up of int
//    
//module Command =
//    let fromValue (str, value) =
//        match str with
//        | "forward" -> Forward value
//        | "down" -> Down value
//        | "up" -> Up value
        
let readFile() =
    File.ReadAllLines("../../../input2") |> Array.toList |> List.map(fun s -> s.Split(" ")) |> List.map(fun f -> f.[0], (f.[1] |> int))
    
let processDepth (acc: int) (c: string * int) =
    match fst c with
    | "up" -> acc - snd c
    | "down" -> acc + snd c 
    
let test = [("forward",5);("down", 5);("forward", 8);("up", 3);("down", 8);("forward", 2)]

let getDirectionsFirst() =
    //let commands = test
    let commands = readFile()
    let horizontal =
        commands
        |> List.where(fun f -> fst f = "forward")
        |> List.map (fun f ->  snd f)
        |> List.sum
    let depthCommands =
        commands
        |> List.where(fun f -> fst f = "up" || fst f = "down")
    let vertical =
        depthCommands
        |> List.fold processDepth 0
    (vertical * horizontal)
    
let getDirectionsSecond() =
    //let commands = test
    let commands = readFile()
    let mutable aim = 0
    let mutable depth = 0
    let mutable horizontal = 0
    
    for command, value in commands do        
        match command with
        | "forward" ->
            horizontal <- horizontal + value
            depth <- depth + aim*value
        | "up" -> aim <- aim - value
        | "down" -> aim <- aim + value
    (horizontal * depth)