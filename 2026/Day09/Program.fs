
let data = [|
    ".........."
    ".|.F..|..."
    "..|....-.."
    "...L.F-..J"
    "L...#...-."
    ".....-...|"
    "..7#L..|.."
    "|........."
    "..||..-.-."
    ".........."
|]
// let data = System.IO.File.ReadAllText data

let mx = data[0].Length - 1
let my = data.Length - 1
let mutable grid = data |> Seq.mapi (fun y line -> line |> Seq.mapi (fun x c -> (x, y), c)) |> Seq.collect id |> Map.ofSeq

// find adjacent. if set to a connecting trace, then its valid and restricts how many other edges can be used
// if blocked or out of bounds, then it reduces the possible connections

let present pos options =
    Seq.contains grid[pos] options

let traceOptions = 
    seq {
        '-', fun (x, y) -> x > 0 && x < mx && present (x-1, y) [|'-';'F';'L'|] && present (x+1, y) [|'-';'J';'7'|]
        '|', fun (x, y) -> y > 0 && y < my && present (x, y-1) [|'|';'F';'7'|] && present (x, y+1) [|'|';'J';'L'|]
    }

let possibleAt (x, y) =
    let adjacent = 
        seq {
            if x <> 0 && Seq.contains grid[(x-1, y)] [|'-';'F';'L'|] then yield (-1, 0)
            if y <> 0 && Seq.contains grid[(x, y-1)] [|'|';'F';'7'|] then yield (0, -1)
            if x < data[0].Length-1 && Seq.contains grid[(x+1, y)] [|'-';'7';'J'|]  then yield (1, 0)
            if y < data.Length-1 && Seq.contains grid[(x, y+1)] [|'|';'J';'L'|]  then yield (0, 1)
        }
        |> Set.ofSeq
    if adjacent = Set.ofSeq [(-1, 0);(0, -1)] then Some 'J'
    else if adjacent = Set.ofSeq [(-1, 0);(1, 0)] then Some '-'
    else if adjacent = Set.ofSeq [(-1, 0);(0, 1)] then Some '7'
    else if adjacent = Set.ofSeq [(0, -1);(0, 1)] then Some '|'
    else if adjacent = Set.ofSeq [(0, -1);(1, 0)] then Some 'L'
    else if adjacent = Set.ofSeq [(0, 1);(1, 0)] then Some 'F'
    else if x = 0 && y = 0 then Some 'F'
    else if x = 0 && y = data.Length-1 then Some 'L'
    else if x = data[0].Length-1 && y = 0 then Some '7'
    else if x = data[0].Length-1 && y = data.Length-1 then Some 'J'
    else None
    
let rec filler () =
    let found = grid |> Map.tryPick (fun pos c -> if c = '.' then possibleAt pos |> Option.map (fun v -> pos, v) else None)
    match found with 
    | None -> () 
    | Some (pos, c) ->
        printfn "filled %A with %c" pos c
        grid <- Map.add pos c grid
        filler ()

filler ()