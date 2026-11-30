#!/usr/bin/env -S dotnet fsi
#nowarn 25
#r "nuget: Fake.Core.Process"

open Fake.Core

let homeDir = System.Environment.GetEnvironmentVariable("HOME")

let nextDay =
    System.IO.Directory.EnumerateDirectories(".", "Day*")
    |> Seq.map (fun s -> int s[5..])
    |> Seq.sort
    |> Seq.tryLast
    |> Option.defaultValue 0
    |> (+) 1
    |> sprintf "Day%02d"

let run (cmd :: args) =
    CreateProcess.fromRawCommand cmd args |> Proc.run |> ignore

do run [ "dotnet"; "new"; "console"; "-lang"; "F#"; "-o"; nextDay ]

do run [ "cp"; "-f"; "Program.fs"; $"{nextDay}/Program.fs" ]

do
    run
        [
            "dotnet"
            "add"
            nextDay
            "reference"
            $"{homeDir}/cpro/snippets/GLib/GLib.fsproj"
        ]
