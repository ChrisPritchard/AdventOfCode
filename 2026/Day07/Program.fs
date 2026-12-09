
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

let mutable memo = Map.empty
let rec findPos key =
    match Map.tryFind key memo with
    | Some coord -> coord
    | None ->
        match instructions |> Array.tryPick (fun (a, b) -> if a = key then tryApply b else None) with
        | Some pos ->
            memo <- Map.add key pos memo
            pos
        | None ->
            failwithf "unable to determine position of %s" key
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
