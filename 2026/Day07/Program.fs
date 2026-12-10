
// let data = [|
//     "A is at 10606,13707"
//     "B is +17,-161 from A"
//     "C is -91,+60 from D"
//     "E is at 10379,13888"
//     "G is +0,-0 from H"
//     "SHOVEL is between F and C"
//     "F is at 9960,13817"
//     "D is between E and B"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

type Instruction = 
    | Coord of int * int
    | Diff of int * int * string
    | Between of string * string

let parse = System.Int32.Parse

let instructions = 
    data |> Array.map (fun line ->
        let parts = line.Split ' '
        if parts[2] = "at" then
            let coordText = parts[3].Split ','
            parts[0], Coord (parse coordText[0], parse coordText[1])
        else if parts[3] = "from" then
            let coordText = parts[2].Split (",+".ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries)
            parts[0], Diff (parse coordText[0], parse coordText[1], parts[4])
        else
            parts[0], Between (parts[3], parts[5]))

let byKey = instructions |> Array.groupBy fst |> Array.map (fun (a, b) -> a, Array.map snd b) |> Map.ofArray

let mutable memo = Map.empty
let rec findPos key =
    match Map.tryFind key memo with
    | Some coord -> coord
    | None ->
        let pos = byKey[key] |> Array.pick tryApply
        memo <- Map.add key pos memo
        pos
and tryApply = function
    | Coord (x, y) -> Some (x, y)
    | Diff (dx, dy, other) ->
        let (ox, oy) = findPos other
        Some (ox + dx, oy + dy)
    | Between (a, b) ->
        let (x1, y1) = findPos a
        let (x2, y2) = findPos b
        Some ((x2 - x1)/2 + x1, (y2 - y1)/2 + y1)

// Part 1
let (x, y) = findPos "SHOVEL"
printfn "%i,%i" x y

// Part 2

let referencedKeys (a, b) =
    match b with
    | Coord _ -> [a]
    | Diff (_, _, b) -> [a;b]
    | Between (b, c) -> [a;b;c]

let ruleSolvable = function
    | Coord _ -> true
    | Diff (_, _, a) -> Map.containsKey a memo
    | Between (a, b) -> Map.containsKey a memo && Map.containsKey b memo

let ruleRevSolvable key (o, ins) =
    Map.containsKey o memo && 
        match ins with
        | Between (b, c) -> (b = key && Map.containsKey c memo) || (c = key && Map.containsKey b memo)
        | _ -> true // coord will not be there, diff will have the target as its subject

let ruleReferencesKey key (a, ins) =
    a = key || 
        match ins with 
        | Diff (_, _, b) -> b = key
        | Between (a, b) -> a = key || b = key
        | _ -> false

let tryFindPos key =
    try
        findPos key |> ignore
        true
    with _ -> false

let allMissing = 
    instructions 
    |> Seq.collect referencedKeys
    |> Seq.distinct
    |> Seq.filter (tryFindPos >> not)
    |> Seq.map (fun o -> o, instructions |> Array.filter (ruleReferencesKey o))
    |> Seq.toArray

let revSolve (key, (o, ins)) =
    if o = key && ruleSolvable ins then (tryApply ins).Value
    else
        let (x, y) = findPos o
        match ins with
        | Diff (dx, dy, a) when a = key -> (x - dx, y - dy)
        | Between (a, b) when a = key ->
            let (x2, y2) = findPos b
            (x - (x2 - x), y - (y2 - y))
        | Between (a, b) when b = key ->
            let (x2, y2) = findPos a
            (x + (x - x2), y + (y - y2))
        | _ -> failwithf "invalid solvable rule %A" ins

let rec findX () = 
    let unsolved = allMissing |> Seq.filter (fun (o, _) -> not (Map.containsKey o memo))
    try
        let (next, key, rule) = 
            unsolved 
            |> Seq.pick (fun (o, rules) -> 
                rules 
                |> Seq.tryFind (fun (a, ins) -> (a = o && ruleSolvable ins) || (a <> o && ruleRevSolvable o (a, ins)))
                |> Option.map (fun (a, ins) -> o, a, ins))
        
        let pos = revSolve (next, (key, rule))
        if next = "X" then pos
        else
            memo <- Map.add next pos memo
            printfn "solved %s" next
            findX ()
    with _ -> 
        failwithf "couldn't find solvable remainder; left: %i \n%A" (Seq.length unsolved) (Array.ofSeq unsolved)

findX () |> printfn "%A"

// still isnt properly solved: i think the rule set needs to be collapsed to track 'aliases', and as positions are solved, their value in rules is updated to fixed coords (as well as all their aliases)