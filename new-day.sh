day="Day$(dotnet fsi NextDay.fsx)"
dotnet new console -lang F# -o "$day"
cp -f Program.fs "$day/Program.fs"
dotnet add "$day" reference ~/cpro/snippets/GLib/GLib.fsproj
