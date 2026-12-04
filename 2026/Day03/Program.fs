
// let data = [|
//     "#..#..#"
//     "......."
//     "......."
//     "#..#..#"
//     "......."
//     "......."
//     "#..#..#"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

let allPoints = data |> Seq.mapi (fun i line -> line |> Seq.mapi (fun j c -> if c = '#' then Some (i, j) else None)) |> Seq.collect id  |> Seq.choose id |> Array.ofSeq
let pointSet = Set.ofArray allPoints
let maxSize = data[0].Length - 1

// .#...#
// ......
// ......
// ......
// .#...#

// .#.... 
// ....#. 1-1
// ......
// #..... -1-1
// ...#.. 0-2

// ..#... 
// ...... 
// #...#. -2-2 +2-2 
// ...... 
// ..#... 0-4

// Part 1
let checkSquare i j k = 
    let (p2, p3, p4) = ((i, j+k), (i+k, j+k),  (i+k, j))
    Set.contains p2 pointSet && Set.contains p3 pointSet && Set.contains p4 pointSet
allPoints |> Seq.sumBy (fun (i, j) -> 
        let localMax = min (data[0].Length - 1 - i) (data.Length - 1 - j)
        [1..localMax] |> Seq.filter (checkSquare i j) |> Seq.length) 
    |> printfn "%i"

let mutable found = Set.empty

// Part 2
let countSquares i j k = 
    [0..k-1] |> Seq.filter (fun m ->
        let (p1, p2, p3, p4) = ((i, j), (i+m, j+k-m), (i+k, j+k-(2*m)),  (i+k-m, j-m))
        if Set.contains (p1, p2, p3, p4) found then false
        else if Set.contains p2 pointSet && Set.contains p3 pointSet && Set.contains p4 pointSet then
            found <- Set.add (p1, p2, p3, p4) found
            true
        else
            false
    ) |> Seq.length    
allPoints |> Seq.sumBy (fun (i, j) -> 
        [1..data[0].Length] |> Seq.sumBy (countSquares i j)) 
    |> printfn "%i"
