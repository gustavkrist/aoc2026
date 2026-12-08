open GLib.IO

open System.Text.RegularExpressions

type Op =
    | App of string
    | Mul of int
    | Div of int
    | Swap of string * string
    | Oct
    | Bksp

let (|ParseRegex|_|) regex str =
    let m = Regex(regex).Match str

    if m.Success then
        Some(List.tail [ for x in m.Groups -> x.Value ])
    else
        None

let parseOp =
    function
    | ParseRegex @"\[(\d)\]" [ x ] -> App x
    | ParseRegex @"\[\*(\d)\]" [ x ] -> Mul(int x)
    | ParseRegex @"\[/(\d)\]" [ x ] -> Div(int x)
    | ParseRegex @"\[(\d)->(\d)\]" [ x; y ] -> Swap(x, y)
    | "[oct]" -> Oct
    | "[bksp]" -> Bksp
    | _ -> failwith "received unsupported instruction"

let execOp n op =
    let res =
        match op with
        | App x -> n + x
        | Mul x -> string (int n * x)
        | Div x -> string (int n / x)
        | Swap(x, y) -> n.Replace(x, y)
        | Oct -> sprintf "%o" (int n)
        | Bksp -> n[.. n.Length - 2]

    if res.Length <= 4 then
        let res' = res.TrimStart '0'
        if res' = "" then "0" else res'
    else
        n

let part1 buttons =
    let rec aux acc n =
        if acc = 3 then
            Set [ n ]
        else
            buttons
            |> List.map (fun op -> aux (acc + 1) (execOp n op))
            |> Set.unionMany

    aux 0 "0" |> Set.map int |> Seq.sum

// Purely functional, immutable: 27s on input
let part2 buttons =
    let rec aux reached n =
        if Set.contains n reached then
            reached
        else
            let next =
                buttons
                |> List.map (fun op -> execOp n op)
                |> List.filter (fun x -> Set.contains x reached |> not)

            (Set.add n reached, next)
            ||> List.fold (fun r n' -> Set.union r (aux r n'))

    aux Set.empty "0" |> Seq.map int |> Seq.sum


// Using mutable set: 0.1s on input
// let part2 buttons =
//     let reached = HashSet<_>()
//
//     let rec aux n =
//         if reached.Contains(n) then
//             ()
//         else
//             reached.Add(n) |> ignore
//
//             buttons
//             |> List.map (fun op -> execOp n op)
//             |> List.iter (fun n' -> aux n')
//
//     aux "0"
//     reached |> Seq.map int |> Seq.sum

[<EntryPoint>]
let main _ =
    let buttons =
        readLines ()
        |> List.head
        |> fun s -> s.Split " " |> Array.map parseOp |> Array.toList

    printfn "%d" (part1 buttons)
    printfn "%d" (part2 buttons)
    0
