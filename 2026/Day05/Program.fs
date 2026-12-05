
//let data = "[9] [*9] [/2] [1->9] [oct] [bksp]"
let data = System.IO.File.ReadAllText "input.txt"

type Button = 
    | Number of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Oct
    | Backspace

let parse = System.Int32.Parse

let buttons = 
    data.Split (" []".ToCharArray(), System.StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun s -> 
        if s = "oct" then Oct
        else if s = "bksp" then Backspace
        else if s[0] = '*' then Multiply (parse s[1..])
        else if s[0] = '/' then Divide (parse s[1..])
        else if s.Contains "->" then
            let parts = s.Split "->"
            Replace (parse parts[0], parse parts[1])
        else
            Number (parse s))

let apply button number =
    match button, number with
    | Number a, 0 -> a
    | Number a, n -> let s = n.ToString() in parse (s + a.ToString())
    | Replace (a, b), n -> let s = n.ToString() in s.Replace(a.ToString(), b.ToString()) |> parse
    | _, 0 -> 0
    | Multiply a, n -> a * n
    | Divide a, n -> floor (float n / float a) |> int
    | Oct, n -> parse (System.Convert.ToString(n, 8))
    | Backspace, n when n < 10 -> 0
    | Backspace, n -> let s = n.ToString() in parse (s[0..s.Length-2])
    // Gate for part 2 that doesnt affect part 1
    |> fun n -> if n > 9999 then number else n

// Part 1
buttons |> Seq.collect (fun a -> 
    buttons |> Seq.collect (fun b -> 
        buttons |> Seq.map (fun c -> 
            (a, b, c))))
        |> Seq.distinct
        |> Seq.map (fun (a, b, c) -> 0 |> apply a |> apply b |> apply c)
        |> Seq.distinct
        |> Seq.sum
        |> printfn "%i"

// Part 2
let rec search found accs =
    let next = accs |> Array.collect (fun acc -> buttons |> Array.map (fun b -> apply b acc) |> Array.filter (fun n -> not (Set.contains n found)))
    if next.Length = 0 then found
    else
        let newFound = Set.union found (Set.ofSeq next)
        search newFound next
search Set.empty [|0|] |> Seq.sum |> printfn "%i"