open GLib.IO

let addToInnerMap k1 k2 v =
    Map.change k1 (fun s ->
        s |> Option.defaultValue Map.empty |> Map.add k2 v |> Some)

let dists =
    let rec aux map =
        function
        | c1 :: cs when List.length cs >= 6 ->
            let map' =
                cs
                |> List.take 6
                |> List.indexed
                |> List.fold
                    (fun m (i, c2) -> m |> addToInnerMap c1 c2 (i + 1))
                    map

            aux map' cs
        | _ -> map

    aux Map.empty (Seq.toList "roygbvroygbv")

let part1 = List.pairwise >> List.map (fun (a, b) -> dists[a][b]) >> List.sum

let part2 =
    List.sortByDescending (fun c -> dists['r'][c])
    >> fun l -> 'r' :: l
    >> part1

[<EntryPoint>]
let main _ =
    let input = readLines () |> List.head |> Seq.toList
    printfn "%d" (part1 ('r' :: input))
    printfn "%d" (part2 input)
    0
