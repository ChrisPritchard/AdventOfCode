
// let data = [|
//     "#.#.#"
//     "....."
//     "#.#.#"
//     "....."
//     "#.#.#"
// |]
let data = System.IO.File.ReadAllLines "input.txt"

let mutable count = 0

for i in [0..data.Length-2] do
    for j in [0..data[i].Length-2] do
        if data[i][j] = '#' then
            for k in [j+1..data[i].Length-1] do
                if data[i][k] = '#' then
                    let size = k - j
                    if i + size < data.Length then
                        if data[i+size][j] = '#' && data[i+size][k] = '#' then
                            count <- count + 1
printfn "%i" count
