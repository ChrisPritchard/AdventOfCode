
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
// let data = System.IO.File.ReadAllLines "input.txt"

let mutable grid = data |> Seq.mapi (fun y line -> line |> Seq.mapi (fun x c -> (x, y), c)) |> Seq.collect id |> Map.ofSeq

// for any given point: if there are two adjacent traces facing towards it, it can only be the connctor
// otherwise, find the trace that could be there and if just one, choose it

let present orEmpty pos options =
    Seq.contains grid[pos] options || (orEmpty && grid[pos] = '.')

let vd = [|'|';'J';'L'|]
let vu = [|'|';'F';'7'|]
let vl = [|'-';'F';'L'|]
let vr = [|'-';'J';'7'|]
let mx = data[0].Length - 1
let my = data.Length - 1

let traceOptions orEmpty = 
    seq {
        '-', fun (x, y) -> x > 0 && x < mx && present orEmpty (x-1, y) vl && present orEmpty (x+1, y) vr
        '|', fun (x, y) -> y > 0 && y < my && present orEmpty (x, y-1) vu && present orEmpty (x, y+1) vd
        'F', fun (x, y) -> x < mx && y < my && present orEmpty (x+1, y) vr && present orEmpty (x, y+1) vd
        '7', fun (x, y) -> x > 0 && y < my && present orEmpty (x-1, y) vl && present orEmpty (x, y+1) vd
        'L', fun (x, y) -> x < mx && y > 0 && present orEmpty (x+1, y) vr && present orEmpty (x, y-1) vu
        'J', fun (x, y) -> x > 0 && y > 0 && present orEmpty (x-1, y) vl && present orEmpty (x, y-1) vu
    } |> Seq.toArray

let possibleAt (x, y) =
    let required = traceOptions false |> Array.choose (fun (c, predicate) -> if predicate (x, y) then Some c else None)
    if Array.length required = 1 then 
        Some required[0] 
    else 
        let possible = traceOptions true |> Array.choose (fun (c, predicate) -> if predicate (x, y) then Some c else None)
        if Array.length possible = 1 then
            Some possible[0]
        else
            None
    
let rec filler candidates =
    let found = candidates |> Seq.toList |> List.tryPick (fun pos -> possibleAt pos |> Option.map (fun c -> (pos, c)))
    match found with 
    | None -> () 
    | Some (pos, c) ->
        grid <- Map.add pos c grid
        let newCandates = Set.remove pos candidates
        filler newCandates

let startCandidates = grid |> Map.keys |> Seq.filter (fun k -> grid[k] = '.') |> Set.ofSeq
filler startCandidates

let cost ((x, y), c) =
    let posCost = int64 x * 1000L + (1L + int64 y)
    match c with
    | '|' -> 2L * posCost
    | '-' -> 3L * posCost
    | 'F' -> 5L * posCost
    | '7' -> 7L * posCost
    | 'L' -> 11L * posCost
    | 'J' -> 13L * posCost
    | _ -> 0L

// for i in [0..my] do
//     for j in [0..mx] do
//         printf "%c" grid[(j, i)]
//     printfn ""

// Part 1
grid |> Map.toArray |> Array.sumBy cost |> printfn "%i"

// very slow - could be improved by calculating possibles at every position once, then reducing as elements are updated
// establish the grid. for each ., identify if it has a fixed set of traces near by. if so set it to (1, valid). 
// else check how many possible traces it can have, set that to (count, valid set)

// process, priorised queue by count. when updating a 1 to something, we need to recheck its neihbours and update their counts
// the queue can then be resorted.