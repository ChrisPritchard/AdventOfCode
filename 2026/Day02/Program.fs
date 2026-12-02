
let pattern = "roygbv"

let steps = 
    pattern |> Seq.mapi (fun i c -> 
        pattern |> Seq.mapi (fun i2 c2 -> 
            (c, c2),  if i2 = i then 6 else if i2 > i then i2 - i else (6 - i) + i2))
    |> Seq.collect id
    |> Map.ofSeq

// let program = "obbvb"
let program = System.IO.File.ReadAllText "input.txt"

program |> Seq.fold (fun (acc, c) t -> acc + steps[(c, t)], t) (0, 'r') |> fst |> printfn "%i"
