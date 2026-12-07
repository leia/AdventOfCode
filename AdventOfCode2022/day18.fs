module AdventOfCode.AdventOfCode2022.day18

open System
open System.Xml.Schema

type Coords = {
    x: int
    y: int
    z: int
}

let private toCoords (s: string []): Coords =
    {
      x = s[0] |> int
      y = s[1] |> int
      z = s[2] |> int
    }
    
let (^) (s: int) (p: int) = Math.Pow(s, p)
    
let touching = ResizeArray<Coords * Coords>()
let private areTouching (c1: Coords) (c2: Coords) =
    let r = Math.Sqrt(((c1.x - c2.x)^2) + ((c1.y - c2.y)^2) + ((c1.z - c2.z)^2))
    
    if r <= 1 then touching.Add(c1, c2)
    
let toSides (s: float []) =
    seq {
    (s[0]+0.5), s[1], s[2];
    (s[0]-0.5), s[1], s[2];
    s[0], (s[1]+0.5), s[2];
    s[0], (s[1]-0.5), s[2];
    s[0], s[1], (s[2]+0.5);
    s[0], s[1], (s[2]-0.5)} 
    
let firstPart(data: string seq) =    
    let toRemove =
        data
        |> Seq.map(fun s -> s.Split(",") |> Array.map float)
        |> Seq.map toSides
        |> Seq.concat
        |> Seq.groupBy(fun f -> f)
        |> Seq.map(fun (x,y) -> (y |> Seq.length))
        |> Seq.where(fun f -> f = 1)
        |> Seq.length
     
    toRemove
    
let secondPart(data: string seq) = ()
    // let cubes =
    //     data
    //     |> Seq.map(fun s -> s.Split(",") |> Array.map int)
    //     |> Seq.map(fun s -> s[0], s[1], s[2])
    //     
    // let maxX, minX =
    //     let xs = cubes |> Seq.map(fun (x, _, _) -> x)
    //     xs |> Seq.max, xs |> Seq.min
    //
    // let maxY, minY =
    //     let ys = cubes |> Seq.map(fun (_, y, _) -> y)
    //     ys |> Seq.max, ys |> Seq.min
    //     
    // let maxZ, minZ =
    //     let zs = cubes |> Seq.map(fun (_, _, z) -> z)
    //     zs |> Seq.max, zs |> Seq.min
    //     
    //     //|> Seq.sortBy(fun (x, y, _) -> x, y)
    //     //|> Seq.toArray
    //     // |> Seq.concat
    //     // |> Seq.groupBy(fun f -> f)
    //     // |> Seq.map(fun (x,y) -> x, (y |> Seq.length))
    //     // |> Seq.where(fun f -> (snd f) = 1)
    //     // |> Seq.map fst
    //     // |> Seq.sortBy(fun (x, y, _) -> x, y)
    //     // |> Seq.toArray
    //  
    // cubes 
    