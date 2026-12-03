open GLib.Array2D
open GLib.IO

let solve filter grid =
    let lenX = Array2D.length1 grid
    let lenY = Array2D.length2 grid

    let inBounds (x, y) =
        x >= 0 && x < lenX && y >= 0 && y < lenY

    let hasTree (x, y) = grid[x, y] = '#'

    (0, grid)
    ||> Array2D.foldi (fun i j squares c ->
        if c <> '#' then
            squares
        else
            (squares,
             List.allPairs [ 0 .. lenX - i ] [ 1 .. lenY - j ]
             |> List.filter filter)
            ||> List.fold (fun acc (d1, d2) ->
                let points =
                    [
                        i + d1, j + d2
                        i + d2, j - d1
                        i + d1 + d2, j - d1 + d2
                    ]

                if List.forall (fun p -> inBounds p && hasTree p) points then
                    acc + 1
                else
                    acc))

let part1 = solve (fun (x, _) -> x = 0)
let part2 = solve (fun _ -> true)

[<EntryPoint>]
let main _ =
    let grid = readLines () |> List.map Seq.toArray |> array2D
    printfn "%d" (part1 grid)
    printfn "%d" (part2 grid)
    0
