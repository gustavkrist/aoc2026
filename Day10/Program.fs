open GLib.IO
open GLib.Array2D
open GLib.Grid
open GLib.Graph

let createGraph grid =
    let robots, shelters =
        (([], []), grid) ||> Array2D.foldi (fun i j (rs, ss) ->
            function
            | '@' -> (i, j) :: rs, ss
            | 'S' -> rs, (i, j) :: ss
            | _ -> rs, ss
        )
    let graph =
        Grid.createGraphFromCharGrid Grid.getAdj (fun _ _ _ -> true) (set ['.'; '@'; 'S']) grid
        |> Map.map (fun _ v -> v |> Set.map (fun x -> x, 1))
    set robots, set shelters, graph

let splitListBy delim lst =
    (lst, ([], []))
    ||> List.foldBack (fun x (xs, xss) ->
        if x = delim then [], xs :: xss else x :: xs, xss)
    |> fun (xs, xss) -> xs :: xss

let solveGrid (robots, shelters, graph) =
    ((shelters, 0), robots)
    ||> Set.fold (fun (ss, acc) r ->
        let s, dist =
            ss
            |> Set.map (fun s -> s, Graph.shortestPath r s graph |> fst)
            |> Seq.minBy snd
        Set.remove s ss, acc + dist)
    |> snd

let part1 = List.map solveGrid >> List.map int64 >> List.reduce (*)

let part2 input = 0

[<EntryPoint>]
let main _ =
    let grids = readLines () |> splitListBy "" |> List.map array2D |> List.map createGraph
    printfn "%d" (part1 grids)
    printfn "%d" (part2 grids)
    0
