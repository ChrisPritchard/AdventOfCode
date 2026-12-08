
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

let rec lineFill grid visited (x, y) =
    if x = 41 then
        lineFill grid visited (0, y+1)
    else if Map.containsKey (x, y) grid then 
        lineFill grid visited (x+1, y)
    else
        let next = rules |> Array.tryFind (fun (a, (s, c)) -> 
            if (x = 0 || y = 0 || x = 40 || y = 40) && s = 4 then false
            else
                not (Set.contains a visited) && (x = 0 || Set.contains grid[(x-1,y)] c) && (y = 0 || Set.contains grid[(x, y-1)] c))
        match next with
        | Some (p, (s, _)) -> 
            let newGrid = Map.add (x, y) p grid
            let newVisited = Set.add p visited
            lineFill newGrid newVisited (x + 1, y)
        | None ->
            if x = 0 then grid
            else
                lineFill grid visited (0, y+1)

let tl = Array.pick (fun (a, (s, _)) -> if s = 2 then Some a else None) rules
let startGrid = Map.empty.Add ((0, 0), tl)
let startVisited = Set.empty.Add tl
let finalGrid = lineFill startGrid startVisited (0, 0)

// Part 1
printfn "%i" finalGrid[(20,20)]

// Part 2
let rev = finalGrid |> Map.toArray |> Array.map (fun (a, b) -> b, a) |> Map.ofArray
let transpose = Map.map (fun _ (x, y) -> (y, x))
let flipH = Map.map (fun _ (x, y) -> (40 - x, y))
let flipV = Map.map (fun _ (x, y) -> (x, 40 - y))

let rots = [|
        rev
        rev |> flipH |> transpose
        rev |> flipV |> flipH
        rev |> flipV |> transpose
    |]
let all = rots |> Array.collect (fun g -> [| g; flipH g |])

let diff (x1, y1) (x2, y2) = x1 - x2, y1 - y2
let r1_2 = diff (47, 30) (29, 59)
let r1_3 = diff (47, 30) (56, 35)
let r2_3 = diff (29, 59) (56, 35)

all 
    |> Array.find (fun g -> diff g[1] g[2] = r1_2 && diff g[1] g[3] = r1_3 && diff g[2] g[3] = r2_3) 
    |> fun g -> 
        let (dx, dy) = diff (47, 30) g[1]
        let (tx, ty) = g[2026]
        printfn "%i,%i" (tx + dx) (ty + dy)
