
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
let insMap = Map.ofArray instructions
let rec findPos key =
    if Map.containsKey key memo then memo[key]
    else
        let res = 
            match insMap[key] with
            | Coord (x, y) -> (x, y)
            | Diff (x, y, o) -> let (ox, oy) = findPos o in (x + ox, y + oy)
            | Between (a, b) ->
                let (x1, y1) = findPos a
                let (x2, y2) = findPos b
                (x2 - x1)/2 + x1, (y2 - y1)/2 + y1
        memo <- Map.add key res memo
        res
    

// Part 1
let (fx, fy) = findPos "SHOVEL" 
printfn "%i,%i" fx fy

// Part 2
let odd = instructions |> Array.groupBy fst |> Array.filter (fun (_, b) -> Array.length b > 1)
printfn "%A" odd