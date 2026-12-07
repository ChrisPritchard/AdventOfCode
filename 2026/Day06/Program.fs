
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

let connections = rules |> Map.toArray |> Array.map (fun (a, (_, b)) -> a, Set.ofArray b)
let mutable grid = edge2 |> Map.toArray |> Array.map (fun (a, b) -> b, a) |> Map.ofArray
let mutable visited = Set.empty

for j in [1..40] do
    for i in [1..40] do
        let pos = (i, j)
        printfn "%A: left %i (%A) top %i (%A)" pos grid[(i-1, j)] (i-1, j) grid[(i, j-1)] (i, j-1)
        let elem = connections |> Array.find (fun (a, o) -> not (Set.contains a visited) && Set.contains grid[(i-1, j)] o && Set.contains grid[(i, j-1)] o) |> fst
        visited <- Set.add elem visited
        grid <- Map.add pos elem grid

let finalGrid = grid

// Part 1
printfn "%i" grid[(20,20)]