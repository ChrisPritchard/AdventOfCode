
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
            let directs = instructions |> Array.filter (fun (a, _) -> a = key)
            if directs.Length > 0 then
                directs 
                |> Array.tryPick(
                    function 
                    | Coord (x, y) -> Some (x, y) 
                    | Diff (x, y, o) -> findPos o |> Option.map (fun (ox, oy) -> x + ox, y + oy)
                    | Between (a, b) ->
                        findPos a |> Option.map (fun (x1, y1) -> 
                            findPos b |> Option.map (fun (x2, y2) ->
                                (x2 - x1)/2 + x1, (y2 - y1)/2 + y1)))
            else
                instructions |> Array.tryPick (
                    fun (a, i) -> 
                        match i with
                        | Diff (x, y, o) when o = key -> findPos a |> Option.map (fun (ox, oy) -> ox - x, oy - y)
                        | Between (b1, b2) when b1 = key -> 
                            findPos b2 
                            |> Option.map (fun (b2x, b2y) -> 
                                findPos a 
                                |> Option.map (fun (ax, ay) -> 
                                    ax - (b2x - ax), ay - (b2y - ay)))
                        | Between (b1, b2) when b2 = key -> 
                            findPos b1 
                            |> Option.map (fun (b1x, b1y) -> 
                                findPos a 
                                |> Option.map (fun (ax, ay) -> 
                                    ax + (ax - b1x), ay + (ay - b1y)))
                        | _ -> None)
        memo <- Map.add key res memo
        res
    

// Part 1
printfn "%A" (findPos "SHOVEL")

// Part 2
let odd = instructions |> Array.groupBy fst |> Array.filter (fun (_, b) -> Array.length b > 1)
printfn "%A" odd

// WNBTKP is between CVJS and X
// WNBTKP is between CVJS and TBMM
// PH is between TBMM and MKHDFQ
// PH is between MKHDFQ and QG
// QQM is between MKHDFQ and STK
// QG is +71,+108 from PPN