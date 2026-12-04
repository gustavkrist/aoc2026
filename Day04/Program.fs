open GLib.IO

let colors = [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ]

let permute1 c inst =
    if c = '?' then
        colors |> List.map (fun col -> col :: inst)
    else
        [ c :: inst ]

let permute2 c inst = [ c :: inst ]

let cycle lst = Seq.replicate 1000 lst |> Seq.concat

let matches a b =
    if List.length b = 0 then
        false
    else
        Seq.zip a (Seq.rev b |> cycle)
        |> Seq.forall (function
            | '?', _ -> true
            | _, '?' -> true
            | a', b' -> a' = b')

let rec shortestInstruction chars code inst permute =
    if matches code inst then
        inst
    else
        match chars with
        | c :: chars' ->
            permute c inst
            |> List.map (fun inst' ->
                shortestInstruction chars' code inst' permute)
            |> List.minBy List.length
        | [] -> inst

let part1 =
    List.map (fun code ->
        shortestInstruction code code [] permute1 |> List.length)
    >> List.sum

let part2 codes =
    let code = List.concat codes
    shortestInstruction code code [] permute2 |> List.length

[<EntryPoint>]
let main _ =
    let input = readLines () |> List.map (Seq.toList)
    printfn "%d" (part1 input)
    printfn "%d" (part2 input)
    0
