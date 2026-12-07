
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
    |> Array.map (fun (a, b) -> a, Array.map snd b |> Array.distinct |> fun s -> Array.length s, Set.ofArray s)

// plan: we pick a corner, then we follow line by line with a filler. on each line it looks for a connection left (if not 0) and top (if not 0)

let oob (x, y) = x < 0 || y < 0
let add (x, y) (dx, dy) = x + dx, y + dy

let rec lineFill grid visited pos =
    if Map.containsKey pos grid then 
        lineFill grid visited (add (1, 0) pos)
    else
        let left = add (-1, 0) pos
        let top = add (0, -1) pos
        if not (oob left) && not (Map.containsKey left grid) then printfn "from %A, not found, left: %A" pos left
        if not (oob top) && not (Map.containsKey top grid) then printfn "from %A, not found, top: %A" pos top
        let next = rules |> Array.tryFind (fun (a, (_, c)) -> not (Set.contains a visited) && (oob left || Set.contains grid[left] c) && (oob top || Set.contains grid[top] c))
        match next with
        | Some (p, _) -> 
            let newGrid = Map.add pos p grid
            printfn "%A" pos
            let newVisited = Set.add p visited
            lineFill newGrid newVisited (add (1, 0) pos)
        | None ->
            let (x, y) = pos
            if x = 0 then grid
            else
                lineFill grid visited (0, y+1)

let tl = Array.pick (fun (a, (s, _)) -> if s = 2 then Some a else None) rules
let startGrid = Map.empty.Add ((0, 0), tl)
let startVisited = Set.empty.Add tl
let line1 = lineFill startGrid startVisited (0, 0)
printfn "%A" line1