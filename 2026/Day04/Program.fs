
// let data = [|
//     "rgbrgbrgbr"
//     "?rv"
//     "o??v???y"
//     "??bg?v??"
//     "??b?????"
//     "???"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

let findMin (line : string) = 
    [1..line.Length] |> Seq.find (fun len -> 
        let parts = Seq.chunkBySize len line
        [0..len-1] |> Seq.forall (fun i ->
            let chars = parts |> Seq.map (fun s -> if Seq.length s <= i then '?' else Seq.item i s) |> Set.ofSeq
            Set.count chars = 1 || (Set.count chars = 2 && Set.contains '?' chars)
        ) 
    )

// Part 1
data |> Seq.sumBy findMin |> printfn "%i"

// Part 2
data |> String.concat "" |> findMin |> printfn "%i"