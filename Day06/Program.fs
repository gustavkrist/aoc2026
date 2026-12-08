#nowarn 25
open GLib.IO
open GLib.Graph

let createGraph =
    List.fold
        (fun graph (s: string) ->
            let [| nStr; nsStr |] = s.Split("-")

            let n = int nStr
            let ns = nsStr.Split(",") |> Array.map int |> Set.ofArray

            let graph' =
                graph
                |> Map.change n (function
                    | Some(set) ->
                        (set, ns)
                        ||> Set.fold (fun set' n' -> Set.add (n', 1) set')
                        |> Some
                    | None -> ns |> Set.map (fun x -> (x, 1)) |> Some)

            let graph'' =
                (graph', ns)
                ||> Set.fold (fun g n' ->
                    g
                    |> Map.change n' (function
                        | Some set -> Set.add (n, 1) set |> Some
                        | None -> Set [ (n, 1) ] |> Some))

            graph'')
        Map.empty

let part1 graph =
    Graph.allShortestPaths graph
    |> Map.map (fun _ nd ->
        Map.values nd |> Seq.sum |> fun x -> float x / float (Map.count nd))
    |> Map.toList
    |> List.minBy snd
    |> fst

let part2 graph =
    let corner = (graph |> Map.findKey (fun _ v -> Set.count v = 2))

    let side =
        (0, corner)
        |> List.unfold (fun (prev, curr) ->
            if
                Map.containsKey prev graph
                && (Set.count graph[prev]) = 2
                && prev <> corner
            then
                None
            else
                let next =
                    graph[curr]
                    |> Set.map fst
                    |> Set.filter (fun n ->
                        n <> prev && (graph[n] |> Set.count |> (>) 4))
                    |> Seq.head

                Some(curr, (curr, next)))

    let grid =
        (Set.ofList side, side)
        |> List.unfold (fun (seen, lastRow) ->
            if seen.Count = graph.Count then
                None
            else
                let (seen', row) =
                    (lastRow, (seen, []))
                    ||> List.foldBack (fun n (s, r) ->
                        let (n', _) =
                            graph[n]
                            |> Set.filter (fun (x, _) ->
                                Set.contains x s |> not)
                            |> Seq.head

                        Set.add n' s, n' :: r)

                Some(row, (seen', row)))
        |> fun l -> side :: l

    printfn
        "%s"
        (grid
         |> List.map (List.map (sprintf "%04d") >> String.concat "--")
         |> String.concat "\n")

    0

[<EntryPoint>]
let main _ =
    let input = readLines ()
    let graph = createGraph input
    printfn "%d" (part1 graph)
    printfn "%d" (part2 graph)
    0
