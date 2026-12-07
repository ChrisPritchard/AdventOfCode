
// let data = [|
//     "7-8"
//     "6-9,8"
//     "1-4,6"
//     "5-7,6,2"
//     "9-2,4"
//     "3-1"
//     "8-3"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

let parse = System.Int32.Parse
let rules = 
    data 
    |> Array.collect (fun line ->
        let p = line.Split ("-,".ToCharArray()) |> Array.map parse
        p[1..] |> Array.collect (fun o -> [|p[0],o; o,p[0]|]))
    |> Array.groupBy fst
    |> Array.map (fun (a, b) -> a, Array.map snd b |> Array.distinct |> fun s -> Array.length s, s)
    |> Map.ofArray

// strategy: a queue-based system makes sense. find any point where two of its four connections exist on a grid, and place it
// this would require the corners be placed, and edges (corners might have 0 or 1 existing connection to link to, edges have 1)

let tl = Map.findKey (fun _ (s, _) -> s = 2) rules
let tlEdges = snd rules[tl]

let add (x, y) (dx, dy) = x + dx, y + dy

let rec followEdge grid n delta =
    let (_, connects) = rules[n]
    let tryNext = connects |> Array.tryFind (fun o -> not (Map.containsKey o grid) && let (s, _) = rules[o] in s <> 4)
    match tryNext with
    | None -> grid
    | Some next -> 
        let newGrid = Map.add next (add grid[n] delta) grid
        if fst rules[next] = 2 then
            newGrid
        else
            followEdge newGrid next delta

let startGrid = Map.empty |> Map.add tl (0, 0) |> Map.add tlEdges[0] (1, 0)
let edge1 = followEdge startGrid tlEdges[0] (1, 0)
let edge2 = followEdge (Map.add tlEdges[1] (0, 1) edge1) tlEdges[1] (0, 1)
let tr = Map.toArray edge2 |> Seq.maxBy (fun (_, (x, _)) -> x) |> fst
let bl = Map.toArray edge2 |> Seq.maxBy (fun (_, (_, y)) -> y) |> fst
let edge3 = followEdge edge2 tr (0, 1)
let edge4 = followEdge edge3 bl (1, 0)

let rec fill grid =
    let next = rules |> Map.tryFindKey (fun a (s, c) -> not (Map.containsKey a grid) && s = 4 && Array.length (Array.filter (fun co -> Map.containsKey co grid) c) >= 2)
    match next with
    | None -> grid
    | Some n -> 
        let connected = rules[n] |> snd |> Array.choose (fun o -> Map.tryFind o grid)
        let len = float (Array.length connected)
        let mid = (int (floor ((Array.sumBy (fst >> float) connected / len) + 0.5)), int (floor ((Array.sumBy (snd >> float) connected / len) + 0.5)))
        let newGrid = Map.add n mid grid
        fill newGrid

let finalGrid = fill edge4

for i in [0..40] do
    for j in [0..40] do
        match Map.tryFindKey (fun _ b -> b = (i, j)) finalGrid with
        | Some key -> printf "[%4i] " key
        | None -> printf "[####] "
    printfn ""