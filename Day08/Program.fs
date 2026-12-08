#nowarn 25
open GLib.IO
open GLib.Util

let rec password n (s: string) pwStart pwLen =
    let s' = s + (s[n .. n * 2].ToCharArray() |> Array.rev |> System.String)

    if s'.Length > pwStart + pwLen then
        s'[pwStart .. pwStart + pwLen - 1]
    else
        password (n + 1) s' pwStart pwLen

let part1 = password 0

let part2 (seed: string) (pwStart: int) pwLen =
    let addStart = bigint.Parse "100000000000000"
    let pwStartOffset = addStart + bigint pwStart

    let sqrtI n = exp (bigint.Log n / 2.0)  // sqrt of bigint
    let geoSum n = n * (n + 1L) / 2L + int64 seed.Length

    // Inverse of geometric sum + length of seed
    // geoSum n = (n * (n + 1)) / 2 + seed.Length, solve for n (thanks wolframalpha)
    let inv n =
        0.5 * (sqrtI (8I * n - 8I * bigint seed.Length + 1I) - 1.0)

    let startIdx = inv pwStartOffset |> ceil |> int
    let endIdx = geoSum (int64 startIdx)

    let diff = bigint endIdx - pwStartOffset |> int
    let pwStartShort = startIdx + diff

    let pw = password 0 seed (pwStartShort - pwLen) pwLen
    pw.ToCharArray() |> Array.rev |> System.String

[<EntryPoint>]
let main _ =
    let input = readLines ()
    let [ s; ps; pl ] = input
    let [| _; seed |] = s.Split ": "
    let [| _; Integer pwStart |] = ps.Split ": "
    let [| _; Integer pwLen |] = pl.Split ": "
    printfn "%s" (part1 seed (pwStart - 1) pwLen)
    printfn "%s" (part2 seed pwStart pwLen)
    0
