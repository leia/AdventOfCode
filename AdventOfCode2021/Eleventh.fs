module AdventOfCode.AdventOfCode2021.Eleventh
open System.IO

let input =
    File.ReadAllLines("../../../input11")
    |> Array.map (fun s ->
        s.ToCharArray()
        |> Array.map (fun c -> (int) c - (int) '0'))

let inbounds (i, j) =
    i >= 0
    && j >= 0
    && i < input.Length
    && j < input.[i].Length

let neighbors (x, y) =
    [ for i in [ x - 1 .. x + 1 ] do
        for j in [ y - 1 .. y + 1 ] do
            if (i <> x || j <> y) && inbounds (i, j) then
                yield (i, j) ]

let allCoords =
    [ for i in [ 0 .. input.Length - 1 ] do
        for j in [ 0 .. input.[i].Length - 1 ] do
            yield (i, j) ]

let updateAt (index: int) value (arr: 'a [])  =
    arr
    |> Array.mapi(fun i f -> if i = index then value else f)

let update2d (arr: 'a [] []) (i, j) value =
    updateAt i (updateAt j value arr.[i]) arr

let rec step grid =
    let increaseAndPrepareToFlash (g: int [] [], flash) (i, j) =
        let newValue = g.[i].[j] + 1

        let newFlash =
            if newValue > 9 then
                (i, j) :: flash
            else
                flash

        update2d g (i, j) newValue, newFlash

    let rec processFlash count (g: int [] []) flash =
        match flash with
        | [] -> count, g
        | (i, j) :: tail when g.[i].[j] = 0 -> processFlash count g tail
        | pt :: tail ->
            let newGrid, newFlash =
                neighbors pt
                |> List.filter (fun (ni, nj) -> g.[ni].[nj] > 0)
                |> List.fold increaseAndPrepareToFlash (g, tail)
                |> fun (g, f) -> update2d g pt 0, f

            processFlash (count + 1) newGrid newFlash

    let newGrid, flash =
        allCoords
        |> Seq.fold increaseAndPrepareToFlash (grid, [])

    processFlash 0 newGrid flash

// `step` already has the right shape to be a generator function for `unfold`.
// It returns a pair (count, nextGrid), which means flashes will return
// a list with the counts and use nextGrid as state internally.
let flashes = Seq.unfold (step >> Some) input

let part1() = flashes |> Seq.take 100 |> Seq.sum

let part2() =
    flashes
    |> Seq.findIndex (fun count -> count = input.Length * input.[0].Length)
    |> (+) 1 // The index in flashes is 0-based