
// let data = [|
//     "#.#.#"
//     "....."
//     "#.#.#"
//     "....."
//     "#.#.#"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

let allPoints = data |> Seq.mapi (fun i line -> line |> Seq.mapi (fun j c -> if c = '#' then Some (i, j) else None)) |> Seq.collect id  |> Seq.choose id |> Array.ofSeq
let pointSet = Set.ofArray allPoints
let maxSize = data[0].Length - 1

// Part 1
allPoints |> Seq.sumBy (fun (i, j) -> 
        let localMax = min (data[0].Length - 1 - i) (data.Length - 1 - j)
        [1..localMax] |> Seq.filter (fun k -> 
            Set.contains (i, j+k) pointSet && Set.contains (i+k, j) pointSet && Set.contains (i+k, j+k) pointSet) 
            |> Seq.length
    ) 
    |> printfn "%i"