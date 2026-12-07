module AdventOfCode2026.Day05

    
let divide (x: int) (y: int) = y / x

let multiply (x: int) (y: int) = x * y

let replace (toReplace: int) (replaceWith: int) (number: int) =
    let str = number.ToString()
    let replaced = str.Replace(toReplace.ToString(), replaceWith.ToString())
    int replaced
    
let octal (x: int) =
   let octalString = System.Convert.ToString(x, 8)
   int octalString
   
let append (y: int) (x: int) =
    if x = 0 then y
    else
        let str = x.ToString() + y.ToString()
        int str
        
let backspace (x: int) =
    let str = x.ToString()
    if str.Length <= 1 then 0
    else
        let newStr = str.Substring(0, str.Length - 1)
        int newStr
        
let getFn (command: string) =
    //can be [/2] 
    if command.Contains("/") then
       let i = command.IndexOf("/")
       let num = command[i+1..command.Length - 2] |> int
       divide num
    else if command.Contains("*") then
       let i = command.IndexOf("*")
       let num = command[i+1..command.Length - 2] |> int
       multiply num
    else if command.Contains("->") then
        let i = command.IndexOf("->")
        let toReplace = command[1..i - 1] |> int
        let replaceWith = command[i + 2..command.Length - 2] |> int
        replace toReplace replaceWith
    else if command.Contains("oct") then
         octal
    else if command.Contains("bksp") then
        backspace
    else
        let num  = command[1..command.Length - 2] |> int
        append num
        
let processInput (input: string seq) = 
    let commands =
        (input |> Seq.head).Split(" ") 
        |> Array.map getFn
        |> Array.append [|id|]
    commands
    
let rec chainCommands  (length: int) (chain: (int -> int) array) (buttons: (int -> int) array) =
    if length = 0 then chain
    else
        let longerChain =
            buttons
            |> Array.collect(fun x ->
                chain
                |> Array.map(fun y -> x >> y))
        chainCommands (length - 1) longerChain buttons  
    
let firstPart (input: string seq) =
    let fns = processInput input
    let res =
        fns
        |> chainCommands 3 [|id|]
        |> Seq.map(fun f -> f 0)
        |> Seq.distinct
        |> Seq.sum      
    res

let secondPart (input: string seq) = ()
