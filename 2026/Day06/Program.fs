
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
    |> Array.map (fun (a, b) -> a, Array.map snd b |> Array.distinct |> fun s -> Array.length s, s)
    |> Map.ofArray

// strategy: a queue-based system makes sense. find any point where two of its four connections exist on a grid, and place it
// this would require the corners be placed, and edges (corners might have 0 or 1 existing connection to link to, edges have 1)

let tl = Map.findKey (fun _ (s, _) -> s = 2) rules
let tlEdges = rules[tl] |> snd

let rec followEdge points edge (x, y) (dx, dy) =
    let nextPoint = (x + dx, y + dy)
    let nextPoints = Map.add edge nextPoint points
    printfn "%i: %A" s o
    if s = 2 then points
    else
        let next = o |> Array.find (fun e -> not (Map.containsKey e points) && let (s2, _) = rules[e] in s2 <> 4)
        followEdge nextPoints next nextPoint (dx, dy)

let firstEdge = followEdge (Map.add tl (0, 0) Map.empty) tlEdges[0] (0, 0) (1, 0)
let second = followEdge firstEdge tlEdges[1] (0, 0) (0, 1)

printfn "%A" second
