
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
    | Coord of int * int
    | Equiv of string
    | Diff of int * int * string
    | InLine of LinePos * string * string
and LinePos = 
    | Between
    | First
    | Last

let parse = System.Int32.Parse

let baseInstructions = 
    data |> Array.collect (fun line ->
        let parts = line.Split ' '
        if parts[2] = "at" then
            let coordText = parts[3].Split ','
            [|
                parts[0], Coord (parse coordText[0], parse coordText[1])
            |]
        else if parts[3] = "from" then
            let coordText = parts[2].Split (",+".ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries)
            let (dx, dy) = (parse coordText[0], parse coordText[1])
            [|
                parts[0], Diff (dx, dy, parts[4])
                parts[4], Diff (-dx, -dy, parts[0])
            |]
        else
            [|
                parts[3], InLine (First, parts[0], parts[5])
                parts[0], InLine (Between, parts[3], parts[5])
                parts[5], InLine (Last, parts[3], parts[0])
            |]
    )
let dupRules = 
    baseInstructions 
    |> Array.collect (fun (k, r) -> 
        baseInstructions |> Array.filter (fun (k2, r2) -> k <> k2 && r2 = r)
        |> Array.map (fun (k2, _) -> if k > k2 then (k, k2) else (k2, k)))
    |> Array.distinct
    |> Array.map (fun (k, k2) -> k, Equiv k2)
let dupConds = 
    baseInstructions 
    |> Array.collect (fun (k, r) -> 
        baseInstructions 
        |> Array.filter (fun (k2, _) -> k = k2)
        |> Array.choose (fun (_, r2) -> 
            match r, r2 with
            | Diff (x1, y1, a), Diff (x2, y2, b) when x1 = x2 && y1 = y2 && a <> b -> if a > b then Some (a, b) else Some (b, a)
            | InLine (Between, a, b), InLine (Between, c, d) when a = c && b <> d -> if b > d then Some (b, d) else Some (d, b)
            | InLine (Between, a, b), InLine (Between, d, c) when a = c && b <> d -> if b > d then Some (b, d) else Some (d, b)
            | InLine (t1, a, b), InLine (t2, c, d) when t1 = t2 && a = c && b <> d -> if b > d then Some (b, d) else Some (d, b)
            | InLine (t1, b, a), InLine (t2, d, c) when t1 = t2 && a = c && b <> d -> if b > d then Some (b, d) else Some (d, b)
            | _ -> None))
    |> Array.distinct
    |> Array.map (fun (k, k2) -> k, Equiv k2)

let instructions = baseInstructions |> Array.append dupRules |> Array.append dupConds

let canBeSolved found = function
    | Coord _ -> true
    | Diff (_, _, a) when Map.containsKey a found -> true
    | InLine (_, a, b) when Map.containsKey a found && Map.containsKey b found -> true
    | Equiv a when Map.containsKey a found -> true
    | _ -> false

let rec fillMap acc rem =
    let next = rem |> Set.filter (fun (k, r) -> Map.containsKey k acc || canBeSolved acc r)
    if Set.count next = 0 then
        for (k, r) in rem do
            printfn "%s -> %A" k r
        printfn "failed to find more solvable rules. rem count: %i" (Set.count rem)
        acc
    else
        let nacc = (acc, next) ||> Set.fold (fun a (k, r) -> 
            if Map.containsKey k a then a
            else
                Map.add k (apply a r) a)
        let nrem = Set.difference rem next
        if Set.count nrem = 0 then 
            nacc
        else
            fillMap nacc nrem
and apply found = function
    | Coord (x, y) -> (x, y)
    | Diff (dx, dy, a) -> let (x, y) = found[a] in (x + dx, y + dy)
    | Equiv (a) -> found[a]
    | InLine (lineType, a, b) ->
        let (x1, y1) = found[a]
        let (x2, y2) = found[b]
        match lineType with
        | Between -> ((x2 - x1)/2 + x1, (y2 - y1)/2 + y1)
        | First -> (x1 - (x2 - x1), y1 - (y2 - y1))
        | Last -> (x2 + (x2 - x1),y2 + (y2 - y1))

let ruleSet = Set.ofArray instructions
let found = fillMap Map.empty ruleSet

// Part 1
let (x, y) = found["SHOVEL"]
printfn "%i,%i" x y

// Part 2
let (x2, y2) = found["X"]
printfn "%i,%i" x2 y2
