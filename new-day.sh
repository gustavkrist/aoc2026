dotnet new console -lang F# -o "Day$1"
cp -f Program.fs "Day$1/Program.fs"
dotnet add "Day$1" reference ~/cpro/snippets/GLib/GLib.fsproj
