open GLib.IO
open GLib.Deque
open GLib.Util

type Point = { x: int; y: int }

type Location =
    | Exact of Point
    | Relative of string * Point
    | Between of string * string
    | Opposite of string * string

let computeRelative { x = x; y = y } { x = dx; y = dy } =
    { x = x + dx; y = y + dy }

let computeBetween { x = x1; y = y1 } { x = x2; y = y2 } =
    { x = (x1 + x2) / 2; y = (y1 + y2) / 2 }

let computeOpposite { x = x1; y = y1 } { x = x2; y = y2 } =
    { x = 2 * x1 - x2; y = 2 * y1 - y2 }

let parseLocation =
    function
    | ParseRegex @"([A-Z]+) is at (-?\d+),(-?\d+)" [ id; Integer x; Integer y ] ->
        [ (id, Exact { x = x; y = y }) ]

    | ParseRegex @"([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)" [ id
                                                                    Integer x
                                                                    Integer y
                                                                    rel ] ->
        [
            id, Relative(rel, { x = x; y = y })
            rel, Relative(id, { x = -x; y = -y })
        ]
    | ParseRegex @"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" [ id; a; b ] ->
        [ id, Between(a, b); id, Between(b, a); a, Opposite(id, b); b, Opposite(id, a) ]
    | _ -> failwith "invalid line"

let getCoords (locs: Map<string, Set<Location>>) =
    let rec loc deq coords sinceLastRemoval stopAt =
        if Deque.isEmpty deq || sinceLastRemoval >= stopAt then
            printfn "%A" (Deque.toList deq |> String.concat "; ")
            printfn "%d/%d" (Deque.Length deq) stopAt
            coords
        else
            let pos, deq' = Deque.popFront deq

            if pos = "KVW" && Map.containsKey "WTRMQ" coords then
                printfn "%A" pos

            Map.find pos locs
            |> Seq.map (fun loc ->
                let coord =
                    match loc with
                    | Exact p -> Some p
                    | Relative(rel, offset) ->
                        Map.tryFind rel coords
                        |> Option.map (fun relp -> computeRelative relp offset)
                    | Between(a, b) ->
                        Map.tryFind a coords
                        |> Option.bind (fun ap ->
                            Map.tryFind b coords
                            |> Option.map (fun bp -> computeBetween ap bp))
                    | Opposite(mid, side) ->
                        Map.tryFind mid coords
                        |> Option.bind (fun midp ->
                            Map.tryFind side coords
                            |> Option.map (fun sidep ->
                                computeOpposite midp sidep))

                if coord.IsSome then
                    coord
                else
                    locs
                    |> Map.filter (fun _ v -> Set.contains loc v)
                    |> Map.keys
                    |> Seq.map (fun p -> Map.tryFind p coords)
                    |> Seq.filter Option.isSome
                    |> Seq.tryHead
                    |> Option.bind id
            )
            |> Seq.filter Option.isSome
            |> Seq.map Option.get
            |> Seq.tryHead
            |> function
                | Some p -> loc deq' (Map.add pos p coords) 0 stopAt
                | None ->
                    let deq'' = Deque.pushBack pos deq'
                    loc deq'' coords (sinceLastRemoval + 1) stopAt

    let deq = Deque(Map.keys locs |> Seq.toList, [])
    loc deq Map.empty 0 (Deque.Length deq)
    // loc deq (Map.ofList [("MPK", { x = 0; y = 0})]) 0 (Deque.Length deq)

let dist { x = x1; y = y1 } { x = x2; y = y2 } = abs (x1 - x2) + abs (y1 - y2)

let part1 coords =
    let { x = x; y = y } = Map.find "SHOVEL" coords
    sprintf "%d,%d" x y

let part2 (coords: Map<string, Point>) =
    // let dists =
    //     coords
    //     |> Map.keys
    //     |> Seq.map (fun p1 ->
    //         let ds =
    //             Map.keys coords
    //             |> Seq.map (fun p2 -> dist coords[p1] coords[p2])
    //             |> Seq.groupBy id
    //             |> Seq.map (fun (a, b) -> a, Seq.length b)
    //             |> Map.ofSeq
    //
    //         p1, ds)
    //     |> Map.ofSeq
    //
    // let commonDist, _ =
    //     dists
    //     |> Map.values
    //     |> Seq.collect Map.toList
    //     |> Seq.groupBy fst
    //     |> Seq.map (fun (a, b) -> a, b |> Seq.map snd |> Seq.sum)
    //     |> Seq.filter (fun (a, _) -> a > 0)
    //     |> Seq.maxBy snd

    // let X =
    //     dists
    //      |> Map.toList
    //      |> List.find (fun (_, map) ->
    //          Map.tryFind commonDist map |> Option.defaultValue 0 |> (=) 4)
    //      |> fst

    // let { x = x; y = y } = Map.find X coords
    // sprintf "%d,%d" x y

    // printfn "%A" (coords.Count)
    let xs = Map.values coords |> Seq.map (fun { x = x; y = y} -> x) |> Set.ofSeq
    let ys = Map.values coords |> Seq.map (fun { x = x; y = y} -> y) |> Set.ofSeq
    let xMin = Seq.min xs
    let xMax = Seq.max xs
    let yMin = Seq.min ys
    let yMax = Seq.max ys
    // printfn "%d <= x <= %d" (Seq.min xs) (Seq.max xs)
    // printfn "%d <= y <= %d" (Seq.min ys) (Seq.max ys)
    // let remappedCoords =
    //     coords |> Map.values |> Seq.map (fun { x = x; y = y } -> x - xMin, y - yMin) |> Set.ofSeq
    // let remappedXs = Seq.sort xs |> Seq.indexed |> Seq.map (fun (a, b) -> b, a) |> Map.ofSeq
    // let remappedYs = Seq.sort ys |> Seq.indexed |> Seq.map (fun (a, b) -> b, a) |> Map.ofSeq
    // let remappedCoords = coords |> Map.values |> Seq.map (fun { x = x; y = y } -> remappedXs[x], remappedYs[y]) |> Set.ofSeq
    // [0..remappedXs.Count] |> List.iter (fun i ->
    //     [0..remappedYs.Count] |> List.iter (fun j ->
    //         if Set.contains (i, j) remappedCoords then
    //             printf "X"
    //         else
    //             printf " "
    //     )
    //     printf "\n"
    // )
    ""

[<EntryPoint>]
let main _ =
    let input = readLines ()

    let locs =
        input
        |> List.collect parseLocation
        |> List.groupBy fst
        |> List.map (fun (a, b) ->
            a, b |> List.map (fun (_, l) -> l) |> Set.ofList)
        |> Map.ofList

    let coords = getCoords locs
    printfn "%s" (part1 coords)
    printfn "%s" (part2 coords)
    0
