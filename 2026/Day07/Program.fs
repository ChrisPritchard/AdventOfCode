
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

// strategy: turn every rule into a series of axioms about its subjects
// meaning c is diff from d becomes two rules, one way and the other

type Instruction = 
    | Coord of string * int * int
    | Diff of string * int * int * string
    | InLine of string * string * string
    | Equiv of string * string

let parse = System.Int32.Parse

let baseInstructions = 
    data |> Array.map (fun line ->
        let parts = line.Split ' '
        if parts[2] = "at" then
            let coordText = parts[3].Split ','
            Coord (parts[0], parse coordText[0], parse coordText[1])
        else if parts[3] = "from" then
            let coordText = parts[2].Split (",+".ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries)
            let (dx, dy) = (parse coordText[0], parse coordText[1])
            Diff (parts[0], dx, dy, parts[4])
        else
            InLine (parts[3], parts[0], parts[5]))

let equivs = 
    baseInstructions |> Array.collect (fun rule ->
        baseInstructions |> Array.choose (fun rule2 -> 
            match rule, rule2 with
            | Diff (a, x, y, b), Diff (a2, x2, y2, b2) when (x, y) = (x2, y2) -> 
                if a = a2 && b <> b2 then Equiv (b, b2) |> Some
                else if a <> a2 && b = b2 then Equiv (a, a2) |> Some
                else None
            | InLine (a, b, c), InLine (a2, b2, c2) ->
                if (a, b) = (a2, b2) && c <> c2 then Equiv (c, c2) |> Some
                else if (a, c) = (a2, c2) && b <> b2 then Equiv (b, b2) |> Some
                else if (b, c) = (b2, c2) && a <> a2 then Equiv (a, a2) |> Some
                else None
            | _ -> None
            ))

let instructions = baseInstructions |> Array.append equivs |> Array.distinct

let isSolved found rule =
    let isFound k = Map.containsKey k found
    match rule with
    | Equiv (a, b) -> isFound a && isFound b
    | Coord (a, _, _) -> isFound a 
    | Diff (a, _, _, b) -> isFound a && isFound b
    | InLine (a, b, c) -> ([a;b;c] |> List.filter isFound |> List.length = 3)

let canBeSolved found rule =
    if isSolved found rule then true
    else
        let isFound k = Map.containsKey k found
        match rule with
        | Equiv (a, b) -> isFound a || isFound b
        | Coord (_, _, _) -> true
        | Diff (a, _, _, b) -> isFound a || isFound b
        | InLine (a, b, c) -> ([a;b;c] |> List.filter isFound |> List.length) = 2

let rec fillMap acc rem =
    let next = rem |> Set.filter (canBeSolved acc)
    if Set.count next = 0 then
        for r in rem do
            printfn "%A" r
        printfn "failed to find more solvable rules. rem count: %i" (Set.count rem)
        acc
    else
        let nacc = (acc, next) ||> Set.fold apply
        let nrem = Set.difference rem next
        if Set.count nrem = 0 then 
            nacc
        else
            fillMap nacc nrem
and apply found rule = 
    if isSolved found rule then found
    else 
        match rule with
        | Equiv (a, b) -> if Map.containsKey a found then Map.add b found[a] found else Map.add a found[b] found
        | Coord (a, x, y) -> Map.add a (x, y) found
        | Diff (a, dx, dy, b) -> 
            if Map.containsKey a found then 
                let (x, y) = found[a]
                Map.add b (x+dx, y+dy) found
            else
                let (x, y) = found[b]
                Map.add a (x-dx, y-dy) found
        | InLine (a, b, c) ->
            match Map.tryFind a found, Map.tryFind b found, Map.tryFind c found with
            | Some (ax, ay), Some(bx, by), None ->
                Map.add c (bx + (bx - ax), by + (by - ay)) found
            | Some (ax, ay), None, Some(cx, cy) ->
                Map.add b (ax + (cx - ax)/2, ay + (cy - ay)/2) found
            | None, Some (bx, by), Some(cx, cy) ->
                Map.add a (bx - (cx - bx), by - (cy - by)) found
            | _ -> found

let ruleSet = Set.ofArray instructions
let found = fillMap Map.empty ruleSet

// Part 1
let (x, y) = found["SHOVEL"]
printfn "%i,%i" x y

// Part 2
let (x2, y2) = found["X"]
printfn "%i,%i" x2 y2
