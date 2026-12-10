#nowarn 25
open GLib.IO
open GLib.Array2D

open System.Threading

let runWithLargeStack (stackSizeInBytes: int) (work: unit -> 'T) : 'T =
    let mutable result = Unchecked.defaultof<'T>
    let mutable caughtException: exn option = None

    let thread =
        Thread(
            ThreadStart(fun () ->
                try
                    result <- work ()
                with ex ->
                    caughtException <- Some ex),
            stackSizeInBytes
        )

    thread.Start()
    thread.Join()

    match caughtException with
    | Some ex -> raise ex
    | None -> result

type Direction =
    | Above
    | Below
    | Left
    | Right

type Adj = { c: char; dir: Direction }

let canConnect =
    function
    | { c = '-'; dir = dir } when dir = Left || dir = Right -> true
    | { c = '|'; dir = dir } when dir = Above || dir = Below -> true
    | { c = 'F'; dir = dir } when dir = Above || dir = Left -> true
    | { c = '7'; dir = dir } when dir = Above || dir = Right -> true
    | { c = 'L'; dir = dir } when dir = Below || dir = Left -> true
    | { c = 'J'; dir = dir } when dir = Below || dir = Right -> true
    | { c = '.' } -> true
    | _ -> false

let deduce =
    function
    | Left, Right -> '-'
    | Above, Below -> '|'
    | Above, Left -> 'J'
    | Above, Right -> 'L'
    | Below, Left -> '7'
    | Below, Right -> 'F'
    | _ -> failwith "shouldn't happen"

let traceTime =
    function
    | '|' -> 2L
    | '-' -> 3L
    | 'F' -> 5L
    | '7' -> 7L
    | 'L' -> 11L
    | 'J' -> 13L
    | _ -> 0L

let getAdj xMax yMax x y =
    [
        (x + 1, y, Below)
        (x - 1, y, Above)
        (x, y + 1, Right)
        (x, y - 1, Left)
    ]
    |> List.filter (fun (x, y, _) -> 0 <= x && x < xMax && 0 <= y && y < yMax)

let deduceTracesStep grid =
    let xMax = Array2D.length1 grid
    let yMax = Array2D.length2 grid

    let arr = Array2D.copy grid

    arr
    |> Array2D.iteri (fun x y ->
        function
        | '.' ->
            let adj =
                getAdj xMax yMax x y
                |> List.map (fun (x, y, dir) -> { c = grid[x, y]; dir = dir })
                |> List.filter canConnect
                |> List.sortBy (fun { dir = dir } -> dir)

            match adj with
            | [ { dir = d1 }; { dir = d2 } ] -> arr[x, y] <- deduce (d1, d2)
            | adj ->
                let deducedAdj = adj |> List.filter (fun { c = c } -> c <> '.')

                match deducedAdj with
                | [ { dir = d1 }; { dir = d2 } ] ->
                    arr[x, y] <- deduce (d1, d2)
                | _ -> ()
        | _ -> ())

    arr

let rec deduceTraces grid =
    let grid' = deduceTracesStep grid
    if grid' <> grid then deduceTraces grid' else grid'

let printTime grid =
    (0L, grid)
    ||> Array2D.foldi (fun x y acc c ->
        let time = (traceTime c) * int64 (1 + x + 1000 * y)
        acc + time)

let adjPoints x y =
    function
    | '-' -> [ x, y - 1, Left; x, y + 1, Right ]
    | '|' -> [ x + 1, y, Below; x - 1, y, Above ]
    | 'J' -> [ x - 1, y, Above; x, y - 1, Left ]
    | 'L' -> [ x - 1, y, Above; x, y + 1, Right ]
    | 'F' -> [ x + 1, y, Below; x, y + 1, Right ]
    | '7' -> [ x + 1, y, Below; x, y - 1, Left ]
    | _ -> failwith "shouldn't happen"

let revDir =
    function
    | Above -> Below
    | Below -> Above
    | Left -> Right
    | Right -> Left

let fillTraces grid =
    let xMax = Array2D.length1 grid
    let yMax = Array2D.length2 grid

    let coordMap =
        grid
        |> Array2D.mapi (fun x y c -> ((x, y), c))
        |> Seq.cast<(int * int) * char>
        |> Map.ofSeq

    let allPoints =
        coordMap |> Map.filter (fun _ v -> v <> '#') |> Map.keys |> Set.ofSeq

    let rec tryNeighbors x y seen (g: Map<int * int, char>) =
        // printfn
        //     "(%d, %d)=%c - seen %d/%d"
        //     x
        //     y
        //     g[(x, y)]
        //     (Set.count seen)
        //     allPoints.Count

        let adj =
            adjPoints x y g[(x, y)]
            |> List.filter (fun (x', y', _) ->
                Set.contains (x', y') seen |> not)
            |> List.filter (fun (x', y', dir) ->
                canConnect { c = g[x', y']; dir = dir })

        let seen' = Set.add (x, y) seen

        if adj.IsEmpty && seen' = allPoints then
            Some g
        else
            (None, adj)
            ||> List.fold (fun res (x', y', dir) ->
                match res with
                | None -> aux (x', y') (x, y, revDir dir) seen' g
                | _ -> res)

    and aux
        (x, y)
        (prev: int * int * Direction)
        (seen: Set<int * int>)
        (g: Map<int * int, char>)
        : Option<Map<int * int, char>> =

        if g[(x, y)] <> '.' then
            tryNeighbors x y seen g
        else
            let adjRequiresConnection =
                getAdj xMax yMax x y
                |> List.filter ((<>) prev)
                |> List.filter (fun (x, y, _) -> g[x, y] <> '.')
                |> List.filter (fun (x, y, dir) ->
                    canConnect { c = g[x, y]; dir = dir })

            match adjRequiresConnection, prev with
            | [ (_, _, dir) ], (_, _, pdir) ->
                let [dir; pdir] = List.sort [dir; pdir]
                let c = deduce (dir, pdir)
                tryNeighbors x y seen (Map.add (x, y) c g)
            | _ ->
                let candidates =
                    [ '-'; '|'; 'J'; 'L'; 'F'; '7' ]
                    |> List.filter (fun c ->
                        let adj =
                            let [ a1; a2 ] = adjPoints x y c

                            if a1 = prev then Some a2
                            elif a2 = prev then Some a1
                            else None

                        match adj with
                        | None -> false
                        | Some(x', y', dir) ->
                            let inBounds =
                                0 <= x' && x' < xMax && 0 <= y' && y' < yMax

                            inBounds && canConnect { c = g[x', y']; dir = dir })

                (None, candidates)
                ||> List.fold (fun res c ->
                    match res with
                    | None -> tryNeighbors x y seen (Map.add (x, y) c g)
                    | _ -> res)


    runWithLargeStack (128 * 1024 * 1024) (fun () ->
        aux (0, 0) (0, 1, Below) Set.empty coordMap
    )
    // aux (0, 0) (0, 1, Below) Set.empty coordMap

let part1 grid =
    let grid' = deduceTraces grid
    printTime grid'

let part2 grid =
    let grid' = deduceTraces grid |> fillTraces |> Option.get

    (0L, grid')
    ||> Map.fold (fun acc (x, y) c ->
        let time = (traceTime c) * int64 (1 + x + 1000 * y)
        acc + time)

[<EntryPoint>]
let main _ =
    let grid = readLines () |> array2D
    printfn "%d" (part1 grid)
    printfn "%d" (part2 grid)
    0
