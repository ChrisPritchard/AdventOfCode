
let pattern = "roygbv"

let steps = 
    pattern |> Seq.mapi (fun i c -> 
        pattern |> Seq.mapi (fun i2 c2 -> 
            (c, c2),  if i2 = i then 6 else if i2 > i then i2 - i else (6 - i) + i2))
    |> Seq.collect id
    |> Map.ofSeq

// let program = "obbvb"
let program = System.IO.File.ReadAllText "input.txt"

// Part 1
program |> Seq.fold (fun (acc, c) t -> acc + steps[(c, t)], t) (0, 'r') |> fst |> printfn "%i"

// Part 2
let start_quota = program |> Seq.groupBy id |> Seq.map (fun (c, ca) -> c, Seq.length ca) |> Map.ofSeq
let rec reorder c s quota =
    if Map.count quota = 0 then
        s
    else
        let n = pattern |> Seq.filter (fun t -> Map.containsKey t quota) |> Seq.sortByDescending (fun t -> steps[(c, t)]) |> Seq.head
        let next_quota = if quota[n] = 1 then Map.remove n quota else Map.add n (quota[n]-1) quota
        reorder n (s + steps[(c, n)]) next_quota

printfn "%i" (reorder 'r' 0 start_quota)