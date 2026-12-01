open GLib.IO

let solve sorter =
    Seq.map int
    >> Seq.groupBy id
    >> sorter (snd >> Seq.length)
    >> Seq.take 3
    >> Seq.map fst
    >> Seq.reduce (*)

let part1 = solve Seq.sortByDescending

let part2 = solve Seq.sortBy

[<EntryPoint>]
let main _ =
    let input = readLines ()
    printfn "%d" (part1 input)
    printfn "%d" (part2 input)
    0
