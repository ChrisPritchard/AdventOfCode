
let data = [|
    "7-8"
    "6-9,8"
    "1-4,6"
    "5-7,6,2"
    "9-2,4"
    "3-1"
    "8-3"
|]
// let data = System.IO.File.ReadAllLines "input.txt"

let parse = System.Int32.Parse
let rules = 
    data 
    |> Array.collect (fun line ->
        let p = line.Split ("-,".ToCharArray()) |> Array.map parse
        p[1..] |> Array.collect (fun o -> [|p[0],o; o,p[0]|]))
    |> Array.groupBy fst
    |> Array.map (fun (a, b) -> a, Array.map snd b)
    |> Map.ofArray

printfn "%A" rules

// let points = 
//     (data, Map.empty) ||> Seq.fold (fun acc line -> 
//         let p = line.Split '-'
//         let p2 = p[1].Split ','
//         let n = parse p[0]
//         let o = Array.map parse p2
//         if Map.contains n acc then
//             let acc = Map.add
//     )