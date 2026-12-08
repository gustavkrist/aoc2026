open GLib.IO
open GLib.Util

open Microsoft.Z3
open System.Collections.Generic

type Location =
    | Exact of string * int * int
    | Relative of string * string * int * int
    | Between of string * string * string

let parseLocation =
    function
    | ParseRegex @"([A-Z]+) is at (-?\d+),(-?\d+)" [ id; Integer x; Integer y ] ->
        (Exact(id, x, y))

    | ParseRegex @"([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)" [ id
                                                                    Integer x
                                                                    Integer y
                                                                    rel ] ->
        Relative(id, rel, x, y)
    | ParseRegex @"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" [ id; a; b ] ->
        Between(id, a, b)
    | _ -> failwith "invalid line"

let part1 () = ""
let part2 () = ""

let solve locs =
    let vars = new Dictionary<_, RealExpr>()
    let ctx = new Context()
    let solver = ctx.MkSolver()

    let getVar (s: string) =
        if vars.ContainsKey s |> not then
            vars[s] <- ctx.MkRealConst(s)

        vars[s]


    locs
    |> List.iter (function
        | Exact(var, x, y) ->
            let vx = getVar $"{var}x"
            let vy = getVar $"{var}y"
            solver.Add(ctx.MkEq(vx, ctx.MkReal(x)))
            solver.Add(ctx.MkEq(vy, ctx.MkReal(y)))
        | Relative(var, rel, dx, dy) ->
            let vx = getVar $"{var}x"
            let vy = getVar $"{var}y"
            let rx = getVar $"{rel}x"
            let ry = getVar $"{rel}y"
            solver.Add(ctx.MkEq(vx, ctx.MkAdd(rx, ctx.MkReal(dx))))
            solver.Add(ctx.MkEq(vy, ctx.MkAdd(ry, ctx.MkReal(dy))))
        | Between(var, r1, r2) ->
            let vx = getVar $"{var}x"
            let vy = getVar $"{var}y"
            let r1x = getVar $"{r1}x"
            let r1y = getVar $"{r1}y"
            let r2x = getVar $"{r2}x"
            let r2y = getVar $"{r2}y"

            solver.Add(
                ctx.MkEq(vx, ctx.MkDiv(ctx.MkAdd(r1x, r2x), ctx.MkReal 2))
            )

            solver.Add(
                ctx.MkEq(vy, ctx.MkDiv(ctx.MkAdd(r1y, r2y), ctx.MkReal 2))
            ))

    match solver.Check() with
    | Status.SATISFIABLE ->
        let model = solver.Model
        let shovelX = (model.Evaluate(getVar "SHOVELx") :?> RatNum).Numerator.Int
        let shovelY = (model.Evaluate(getVar "SHOVELy") :?> RatNum).Numerator.Int
        let xX = (model.Evaluate(getVar "Xx") :?> RatNum).Numerator.Int
        let xY = (model.Evaluate(getVar "Xy") :?> RatNum).Numerator.Int
        let shovelCoords = sprintf "%d,%d" shovelX shovelY
        let xCoords = sprintf "%d,%d" xX xY
        shovelCoords, xCoords
    | _ -> failwith "location equations could not be satisfied"

[<EntryPoint>]
let main _ =
    let input = readLines ()

    let locs = input |> List.map parseLocation

    let sol1, sol2 = solve locs
    printfn "%s" sol1
    printfn "%s" sol2
    0
