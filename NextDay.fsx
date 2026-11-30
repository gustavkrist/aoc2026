#!/usr/bin/env -S dotnet fsi
#r "nuget: UnMango.CliWrap.FSharp"

open UnMango.CliWrap.FSharp

let homeDir = System.Environment.GetEnvironmentVariable("HOME")

let nextDay =
    System.IO.Directory.EnumerateDirectories(".", "Day*")
    |> Seq.map (fun s -> int s[5..])
    |> Seq.sort
    |> Seq.tryLast
    |> Option.defaultValue 0
    |> (+) 1
    |> sprintf "Day%02d"

let createFolder () =
    task {
        let! _ =
            command "dotnet" {
                args [ "new"; "console"; "-lang"; "F#"; "-o"; nextDay ]
                exec
            }

        let! _ =
            command "cp" {
                args [ "-f"; "Program.fs"; $"{nextDay}/Program.fs" ]
                exec
            }

        let! res =
            command "dotnet" {
                args [ "add"; nextDay; "reference"; $"{homeDir}/cpro/snippets/GLib/GLib.fsproj" ]
                exec
            }

        return res.ExitCode
    }

let res = createFolder ()
exit res.Result
