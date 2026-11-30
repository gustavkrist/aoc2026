System.IO.Directory.EnumerateDirectories(".", "Day*")
|> Seq.map (fun s -> int s[5..])
|> Seq.sort
|> Seq.tryLast
|> Option.defaultValue 0
|> (+) 1
|> printfn "%02d"
