
// let data = [|
//     "Seed: abcde"
//     "Password start: 60"
//     "Password length: 8"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

let seed = data[0][6..]
let pstart = System.Int32.Parse (data[1][16..])
let plen = System.Int32.Parse (data[2][17..])

let rec step n (input: string) = 
    if input.Length > pstart + plen then
        input[pstart-1..(pstart-1)+(plen-1)]
    else
        let segment = input[n-1..(n-1)+(n-1)]
        let output = input + (System.String(Seq.rev segment |> Array.ofSeq))
        step (n + 1) output 

// Part 1
step 1 seed |> printfn "%s"