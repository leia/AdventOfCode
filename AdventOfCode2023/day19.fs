module AdventOfCode.AdventOfCode2023.day19

open System.Text.RegularExpressions
open System


type Workflow =
    {
        x: int
        m: int
        a: int
        s: int
    }
    
let private parseWorkflow (data: string): Workflow =
    let matches = Regex.Matches(data, "[xmas]=\d*") |> Seq.map(fun m -> m.Value)
    
    let map =
        matches
        |> Seq.map(fun str ->
            let split = str.Split('=')
            split[0], split[1] |> int)
        |> Map.ofSeq
        
    {
        x = map |> Map.find "x"
        m = map |> Map.find "m"
        a = map |> Map.find "a"
        s = map |> Map.find "s"
    }

let private isLessThan (a: int) (b: int) =
    a < b
let private isBiggerThan (a: int) (b: int) =
    a > b

type SetOfConditiones =
    {
        name: string
        conditions: ((Workflow -> bool) * string) array
    }

let parseRule(line: string) =
    let split = line.Split('{')
    let ruleName = split[0].Trim()
    let ruleData = split[1].Split(",") |> Array.map(fun f -> f.Replace("}", "").Trim())
    
    let res =
        ruleData
        |> Array.map(fun str ->
            let cond, nextRule =
                if Regex.IsMatch(str, "^\w*$") then
                    "x<1", str
                else
                    let s = str.Split(":")
                    s[0], s[1]
            
            if cond.Contains(">") then
                (fun w ->
                    let prop =
                        match cond.Split(">")[0] with
                        | "x" -> w.x
                        | "m" -> w.m
                        | "a" -> w.a
                        | "s" -> w.s
                        
                    let value = cond.Split(">")[1] |> int
                    (isBiggerThan prop value)), nextRule
                 
            else
                (fun w ->
                    let prop =
                        match cond.Split("<")[0] with
                        | "x" -> w.x
                        | "m" -> w.m
                        | "a" -> w.a
                        | "s" -> w.s
                        
                    let value = cond.Split("<")[1] |> int
                    (isLessThan prop value)
                    ), nextRule
            )
    ruleName, res


        
        
let firstPart(data: string seq) =
    let dataArr = data |> Seq.toArray
    let emptyLineIndex = data |> Seq.findIndex (fun x -> x = "")
    let workflows =
        dataArr[emptyLineIndex+1..dataArr.Length-1]
        |> Array.map parseWorkflow
        
    let rules =
        dataArr[0..emptyLineIndex-1]
        |> Array.map parseRule

    let rulesMap = rules |> Map.ofArray
    
    //go through all workflows
    // run each workflow through first set of conditions
    //if the condition is true, send it to the next set of conditions and stop processing the current set of conditions
    //if the rule is false, return false and continue processing the current set of conditions
    
    let rec checkRule (w: Workflow) (conditions: ((Workflow -> bool) * string) array): bool =
        let s =
            conditions
            |> Seq.map(fun f ->
                let cond, nextRuleName = f                
                if cond w |> not then
                    false, true
                else
                    if (nextRuleName = "R") then
                        false, false
                    else if (nextRuleName = "A") then
                        true, false
                    else
                        let nextConditions = rulesMap |> Map.find nextRuleName
                        let r = checkRule w nextConditions
                        r, false
                )           
        
        let x = s |> Seq.takeWhile(fun (res, proceed) -> proceed = true ) |> Seq.tryLast |> Option.map fst |> Option.defaultValue (s |> Seq.head |> fst)
        x
        
    let res =
        workflows
        |> Seq.map(fun w -> checkRule w (rules[0] |> snd))
        |> Seq.toList
        
    res
   

let secondPart(data: string seq) = ()