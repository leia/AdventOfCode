module AdventOfCode.AdventOfCode2023.Tests

open AdventOfCode
open AdventOfCode.AdventOfCode2023.input
open NUnit.Framework
open System
    
    
[<Test>]
let ``Day 1 first part`` () =
    let result =
        InputHandler.readTestFile "day1a" 
        |> day1.firstPart
    
    Assert.Equals(142, result)

[<Test>]    
let ``Day 1 second part`` () =
    let result =
        InputHandler.readTestFile "day1a2" 
        |> day1.secondPart
    
    Assert.Equals(281, result)
    
[<Test>]
let ``Day 2 first part`` () =
    let result =
        InputHandler.readTestFile "day2a" 
        |> day2.firstPart
    
    Assert.Equals(8, result)

[<Test>]    
let ``Day 2 second part`` () =
    let result =
        InputHandler.readTestFile "day2a" 
        |> day2.secondPart
    
    Assert.Equals(2286, result)
    
[<Test>]
let ``Day 3 first part`` () =
    let result =
        InputHandler.readTestFile "day3a" 
        |> day3.firstPart
    
    Assert.Equals(4361, result)
    
[<Test>]
let ``Day 3 second part`` () =
    let result =
        InputHandler.readTestFile "day3a" 
        |> day3.secondPart
    
    Assert.Equals(467835, result)
    
[<Test>]
let ``Day 4 first part`` () =
    let result =
        InputHandler.readTestFile "day4a" 
        |> day4.firstPart
    
    Assert.Equals(13, result)
    
[<Test>]
let ``Day 4 second part`` () =
    let result =
        InputHandler.readTestFile "day4a" 
        |> day4.secondPart
    
    Assert.Equals(30, result)
    
[<Test>]
let ``Day 5 first part`` () =
    let result =
        InputHandler.readTestFile "day5a" 
        |> day5.firstPart 
    
    Assert.Equals(35, result)
    
[<Test>]
let ``Day 5 second part`` () =
    let result =
        InputHandler.readTestFile "day5a" 
        |> day5.secondPart 
    
    Assert.Equals(46, result)


[<Test>]    
let ``Day 6 first part`` () =
    let result =
     InputHandler.readTestFile "day6a" 
     |> day6.firstPart 

    Assert.Equals(288, result)
    
[<Test>]
let ``Day 6 second part`` () =
    let result =
        InputHandler.readTestFile "day6a" 
        |> day6.secondPart 
    
    Assert.Equals(71503, result)
    
[<Test>]    
let ``Day 7 first part`` () =
    let result =
     InputHandler.readTestFile "day7a" 
     |> day7.firstPart 
    
    Assert.Equals(6440, result)
    
[<Test>]
let ``Day 7 second part`` () =
    let result =
     InputHandler.readTestFile "day7a" 
     |> day7.secondPart 

    Assert.Equals(5905, result)

// [<Test>]    
// let ``Day 8 first part`` () =
//     let result =
//          InputHandler.readTestFile "day8a" 
//          |> day8.firstPart 
//     
//     Assert.AreEqual(result, 2) 
    
// [<Test>]
// let ``Day 8 second part`` () =
//     let result =
//          InputHandler.readTestFile "day8a" 
//          |> day8.secondPart 
//     
//     Assert.AreEqual(result, ())
    
[<Test>]    
let ``Day 9 first part`` () =
    let result =
         InputHandler.readTestFile "day9a" 
         |> day9.firstPart 
    
    Assert.Equals(114, result)
    
[<Test>]
let ``Day 9 second part`` () =
    let result =
         InputHandler.readTestFile "day9a" 
         |> day9.secondPart 
    
    Assert.Equals(2, result)
 
[<Test>]   
let ``Day 10 first part`` () =
    let result =
         InputHandler.readTestFile "day10a" 
         |> day10.firstPart 
    
    Assert.Equals(8, result) 
    
[<Test>]
let ``Day 10 second part`` () =
    let result =
         InputHandler.readTestFile "day10a2" 
         |> day10.secondPart 
    
    Assert.Equals(4, result)
    
[<Test>]   
let ``Day 11 first part`` () =
    let result =
         InputHandler.readTestFile "day11a" 
         |> day11.firstPart 2L
    
    Assert.Equals(374, result) 
    
[<Test>]
let ``Day 11 second part`` () =
    let result =
         InputHandler.readTestFile "day11a" 
         |> day11.firstPart 100L
    
    Assert.Equals(8410, result)
    
[<Test>]   
let ``Day 12 first part`` () =
    let result =
         InputHandler.readTestFile "day12a" 
         |> day12.firstPart
    
    Assert.Equals(21, result) 
    
[<Test>]
let ``Day 12 second part`` () =
    let result =
         InputHandler.readTestFile "day12a" 
         |> day12.secondPart
    
    Assert.Equals(525152, result)
    
[<Test>]   
let ``Day 13 first part`` () =
    let result =
         InputHandler.readTestFile "day13a" 
         |> day13.firstPart
    
    Assert.Equals(405, result) 
    
[<Test>]
let ``Day 13 second part`` () =
    let result =
         InputHandler.readTestFile "day13a" 
         |> day13.secondPart
    
    Assert.Equals(525152, result)
    
[<Test>]   
let ``Day 14 first part`` () =
    let result =
         InputHandler.readTestFile "day14a" 
         |> day14.firstPart
    
    Assert.Equals(136, result) 
    
[<Test>]
let ``Day 14 second part`` () =
    let result =
         InputHandler.readTestFile "day14a" 
         |> day14.secondPart
    
    Assert.Equals(525152, result)
    
[<Test>]   
let ``Day 15 first part`` () =
    let result =
         InputHandler.readTestFile "day15a" 
         |> day15.firstPart
    
    Assert.Equals(1320, result) 
    
[<Test>]
let ``Day 15 second part`` () =
    let result =
         InputHandler.readTestFile "day15a" 
         |> day15.secondPart
    
    Assert.Equals(145, result)
    
[<Test>]   
let ``Day 16 first part`` () =
    let result =
         InputHandler.readTestFile "day16a" 
         |> day16.firstPart
    
    Assert.Equals(46, result) 
    
[<Test>]
let ``Day 16 second part`` () =
    let result =
         InputHandler.readTestFile "day16a" 
         |> day16.secondPart
    
    Assert.Equals(145, result)
    
[<Test>]   
let ``Day 18 first part`` () =
    let result =
         InputHandler.readTestFile "day18a" 
         |> day18.firstPart
    
    Assert.Equals(62, result) 
    
[<Test>]
let ``Day 18 second part`` () =
    let result =
         InputHandler.readTestFile "day18a" 
         |> day18.secondPart
    
    Assert.Equals(145, result)
    
[<Test>]   
let ``Day 19 first part`` () =
    let result =
         InputHandler.readTestFile "day19a" 
         |> day19.firstPart
    
    Assert.Equals(62, result) 
    
[<Test>]
let ``Day 19 second part`` () =
    let result =
         InputHandler.readTestFile "day19a" 
         |> day19.secondPart
    
    Assert.Equals(145, result) 