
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
    | Equivalence of string

let parse = System.Int32.Parse

let mutable instructions = 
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

let dupRules = 
    instructions 
    |> Array.groupBy snd 
    |> Array.filter (fun (_, b) -> Array.length b > 1)
    |> Array.map (fun (_, b) -> 
        let keys = b |> Array.map fst
        (keys[0], Equivalence (keys[1])))
instructions <- Array.append instructions dupRules

let findEquivalence ruleA ruleB =
    match ruleA, ruleB with
    | Diff (x1, y1, a), Diff (x2, y2, b) when x1 = x2 && y1 = y2 && a <> b -> Some (a, b)
    | Between (a, b), Between (c, d) when a = c && b <> d -> Some (b, d) 
    | Between (a, b), Between (c, d) when a = d && b <> c -> Some (b, c)
    | Between (a, b), Between (c, d) when b = c && a <> d -> Some (a, d)
    | Between (a, b), Between (c, d) when b = d && a <> c -> Some (a, c)
    | Equivalence a, Equivalence b when a <> b -> Some (a, b)
    | _ -> None

let dupConds = 
    instructions 
    |> Array.collect (fun (a, r) -> 
        instructions |> Array.choose (fun (b, r2) -> if a <> b then None else findEquivalence r r2))
    |> Array.map (fun (a, b) -> if a > b then a, Equivalence b else b, Equivalence a)
    |> Array.distinct
instructions <- Array.append instructions dupConds

let mutable memo = Map.empty
let rec findPos key =
    match Map.tryFind key memo with
    | Some coord -> coord
    | None ->
        let pos = instructions |> Array.pick (fun (a, i) -> if a = key then tryApply i else None)
        memo <- Map.add key pos memo
        pos
and tryApply = function
    | Equivalence other -> Some (findPos other)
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
    | Equivalence b -> [a;b]

let ruleSolvable = function
    | Coord _ -> true
    | Diff (_, _, a) -> Map.containsKey a memo
    | Between (a, b) -> Map.containsKey a memo && Map.containsKey b memo
    | Equivalence b -> Map.containsKey b memo

let ruleRevSolvable key (o, ins) =
    Map.containsKey o memo && 
        match ins with
        | Between (b, c) -> (b = key && Map.containsKey c memo) || (c = key && Map.containsKey b memo)
        | _ -> true // coord will not be there, diff will have the target as its subject

let ruleReferencesKey key (a, ins) =
    a = key || 
        match ins with 
        | Diff (_, _, b) -> b = key
        | Between (b, c) -> b = key || c = key
        | Equivalence b -> b = key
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
        | Diff (dx, dy, a) when a = key -> 
            (x - dx, y - dy)
        | Between (a, b) when a = key ->
            let (x2, y2) = findPos b
            (x - (x2 - x), y - (y2 - y))
        | Between (a, b) when b = key ->
            let (x2, y2) = findPos a
            (x + (x - x2), y + (y - y2))
        | Equivalence b when b = key ->
            (x, y)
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
            printfn "solved %s" next
            memo <- Map.add next pos memo
            findX ()
    with _ -> 
        failwithf "couldn't find solvable remainder; left: %i \n%A" (Seq.length unsolved) (Array.ofSeq unsolved)

findX () |> printfn "%A"

// still isnt properly solved: i think the rule set needs to be collapsed to track 'aliases', and as positions are solved, their value in rules is updated to fixed coords (as well as all their aliases)
// how to detect dups? rules where between a and b, and another rule between a and c, suggesting that b and c are the same? how to treat aliases? a fourth rule type, equivalence?

// could encode the rev search instead. 
// find the x rule

// WNBTKP is between CVJS and X
// WNBTKP is between CVJS and TBMM

// TBMM = X

// PH is between TBMM and MKHDFQ
// PH is between MKHDFQ and QG
// QQM is between MKHDFQ and STK

// QG = TBMM = X

// QG is +71,+108 from PPN
// KDFWQ is +71,+108 from PPN

// KDFWQ = QG = TBMM = X

// D is between WVB and KDFWQ
// D is between FCWQM and QRHTDF
// WVB is between MGGKQK and FSRVT

