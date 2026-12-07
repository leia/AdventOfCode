module AdventOfCode.AdventOfCode2021.Fifteenth

open System.Collections.Generic
open System.IO
open System
open System.Text

let readFile() =
    File.ReadAllLines("../../../input15")
    
    
// E = mnozina vsech hran 
// V = mnozina vsech vrcholu
// dv - nejkratsi cesta k danemu vrcholu
// Z - mnozina navstivenych vrcholu
// N - mnozina nenavstivenych vrcholu

type Vertex = {
    x: int
    y: int
    edgeLength: int
    Dv: int
    Pv: string
    neighbors: Vertex seq
}

let countPath(vertices: Vertex seq) =
    let n = ResizeArray<Vertex>(vertices |> Seq.length)
    n.AddRange(vertices)
    let visited = ResizeArray<Vertex>(0)
    
    let xmax = n |> Seq.map(fun f -> f.x)|>  Seq.max 
    let ymax = n |> Seq.map(fun f -> f.y)|>  Seq.max
    let start = n |> Seq.find(fun f -> f.x = 0 && f.y = 0)
    let finish = n |> Seq.find(fun f -> f.x = xmax && f.y = ymax)
    
    let rec proceed(node: Vertex) =
        if n.Count = 0 then ()
        else
            for neighbor in (node.neighbors) do
                let distance = neighbor.edgeLength + node.Dv
                //if (neighbor.Dv < distance) then neighbor <- neighbor TODO
                ()
    visited
    