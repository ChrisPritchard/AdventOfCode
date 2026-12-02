
// let data = [|
//     57
//     57
//     55
//     57
//     76
//     78
//     57
//     45
//     43
//     78
//     43
//     76
//     43
//     78
//     57
//     45
//     57
//     76
//     43
//     43
//     76
// |]

let data = System.IO.File.ReadAllLines "input.txt" |> Seq.map System.Int32.Parse

// part 1
data |> Seq.groupBy id |> Seq.sortByDescending (snd >> Seq.length) |> Seq.take 3 |> Seq.map fst |> Seq.reduce (*) |> printfn "%i"

// part 2
data |> Seq.groupBy id |> Seq.sortBy (snd >> Seq.length) |> Seq.take 3 |> Seq.map fst |> Seq.reduce (*) |> printfn "%i"