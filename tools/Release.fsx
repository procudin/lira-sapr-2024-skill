// dotnet fsi --exec tools/Release.fsx [новая папка для релиза]
// Создаёт локальные файлы. Ничего не отправляет в сеть, кроме обычного восстановления NuGet.
#load "../tests/ReleaseSmoke.fsx"

open System
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Security.Cryptography
open System.Text.Json
open System.Xml.Linq

let (</>) a b = Path.Combine(a, b)

let run cwd program args =
    let start = ProcessStartInfo(program, WorkingDirectory = cwd, UseShellExecute = false)

    for arg in args do
        start.ArgumentList.Add arg

    use child = new Process(StartInfo = start)

    if not (child.Start()) then
        failwith $"Не удалось запустить {program}."

    child.WaitForExit()

    if child.ExitCode <> 0 then
        failwith $"Ошибка {program} {List.head args}. Код {child.ExitCode}."

let checksum path =
    use stream = File.OpenRead path
    Convert.ToHexStringLower(SHA256.HashData stream) + "  " + Path.GetFileName path

// Версии и лицензии берём из тех же пакетов, из которых собран исполняемый файл.
let notices source =
    use doc = JsonDocument.Parse(File.ReadAllText(source </> "src/Lira.Cli/obj/project.assets.json"))
    let assets = doc.RootElement
    let folders = assets.GetProperty("packageFolders").EnumerateObject()

    let framework =
        assets.GetProperty("project").GetProperty("frameworks").EnumerateObject()
        |> Seq.exactlyOne

    let runtime = "Microsoft.NETCore.App.Runtime.win-x64"

    let pack =
        framework.Value.GetProperty("downloadDependencies").EnumerateArray()
        |> Seq.find (fun item -> item.GetProperty("name").GetString() = runtime)

    let version = pack.GetProperty("version").ToString().Trim('[', ']').Split(',') |> Array.head

    let path =
        folders
        |> Seq.map (fun entry -> entry.Name </> runtime.ToLowerInvariant() </> version)
        |> Seq.find Directory.Exists

    let core =
        assets.GetProperty("libraries").EnumerateObject()
        |> Seq.map _.Name
        |> Seq.find (fun name -> name.StartsWith("FSharp.Core/", StringComparison.Ordinal))

    [
        $"Microsoft .NET {version} app host. The self-contained edition also includes the .NET runtime."
        $"{core} — © Microsoft Corporation. All rights reserved. MIT."
        File.ReadAllText(path </> "LICENSE.TXT")
        File.ReadAllText(path </> "THIRD-PARTY-NOTICES.TXT")
    ]
    |> String.concat Environment.NewLine

let publish source scratch standalone =
    let label = if standalone then "win-x64" else "win-x64-net10"
    let stage = scratch </> label
    let skill = stage </> "lira-sapr-2024"
    let bin = skill </> "bin"

    run
        source
        "dotnet"
        [
            "publish"
            "src/Lira.Cli/Lira.Cli.fsproj"
            "-c"
            "Release"
            "-r"
            "win-x64"
            "--self-contained"
            if standalone then "true" else "false"
            "-p:DebugType=none"
            "-p:DebugSymbols=false"
            "-o"
            bin
        ]

    if Directory.GetFiles(bin) <> [| bin </> "lira.exe" |] then
        failwith "Ожидался один исполняемый файл в bin."

    let config =
        source
        </> "src/Lira.Cli/bin/Release/net10.0-windows/win-x64/lira.runtimeconfig.json"

    use doc = JsonDocument.Parse(File.ReadAllText config)
    let options = doc.RootElement.GetProperty("runtimeOptions")
    let embedded, _ = options.TryGetProperty("includedFrameworks")
    let externalRuntime, _ = options.TryGetProperty("framework")

    if embedded <> standalone || externalRuntime = standalone then
        failwith $"Вариант {label} собран с неверным режимом поставки .NET."

    if standalone then
        let linked = source </> "src/Lira.Cli/obj/Release/net10.0-windows/win-x64/linked"
        ReleaseSmoke.verifyEventInterfaces (linked </> "System.Private.CoreLib.dll")

    label, stage, skill

let package source scratch version (licenses: string) (label, stage, skill) =
    File.WriteAllText(skill </> "bin/NOTICE.txt", licenses)

    let copy file =
        let target = skill </> file
        Directory.CreateDirectory(Path.GetDirectoryName target |> nonNull) |> ignore
        File.Copy(source </> file, target)

    [ "SKILL.md"; "README.md"; "LICENSE"; "AGENTS.md"; "agents/openai.yaml" ]
    |> List.iter copy

    for file in Directory.EnumerateFiles(source </> "references") do
        if [ ".md"; ".json" ] |> List.contains (Path.GetExtension file |> nonNull) then
            copy (Path.GetRelativePath(source, file))

    let zip = scratch </> $"lira-sapr-2024-v{version}-{label}.zip"
    ZipFile.CreateFromDirectory(stage, zip, CompressionLevel.Optimal, false)
    ReleaseSmoke.verify version (source </> "tests/Lira.Tests/Fixtures/Hinged") zip (scratch </> ("check-" + label))
    printfn "Проверен %s" (checksum zip)
    zip

let release scratch =
    let root = Path.GetFullPath(__SOURCE_DIRECTORY__ </> "..")
    let source = scratch </> "src"
    let archive = scratch </> "src.zip"
    run root "git" [ "diff"; "--exit-code"; "--stat"; "HEAD"; "--" ]
    run root "git" [ "archive"; "-o"; archive; "HEAD" ]
    ZipFile.ExtractToDirectory(archive, source)

    let props = XDocument.Load(source </> "Directory.Build.props")
    let prefix = props.Descendants(XName.Get "VersionPrefix") |> Seq.exactlyOne
    let version = Version.Parse(prefix.Value).ToString 3

    let dest =
        match Array.tail fsi.CommandLineArgs with
        | [||] -> root </> "outputs" </> ("v" + version)
        | [| folder |] -> Path.GetFullPath folder
        | _ -> failwith "Допустим один аргумент — новый каталог релиза."

    if Path.Exists dest then
        failwith $"Папка уже существует. Выберите новый путь. {dest}"

    run source "dotnet" [ "test"; "Lira.slnx"; "-c"; "Release"; "--"; "RunConfiguration.TreatNoTestsAsError=true" ]
    // Удаляем сборки с отладочными данными и локальными путями перед упаковкой.
    run source "dotnet" [ "clean"; "Lira.slnx"; "-c"; "Release"; "-v"; "quiet" ]

    let bundled = publish source scratch true
    // У варианта с внешней средой нет пакета runtime в project.assets.json.
    // Сохраняем общие лицензии до следующего восстановления пакетов.
    let licenses = notices source
    let managed = publish source scratch false
    let archives = [ bundled; managed ] |> List.map (package source scratch version licenses)

    let sums = scratch </> "SHA256SUMS.txt"
    File.WriteAllLines(sums, List.map checksum archives)
    Directory.CreateDirectory dest |> ignore

    for path in sums :: archives do
        File.Copy(path, dest </> (Path.GetFileName path |> nonNull))

    printfn "Релиз %s готов в %s" version dest

let temp = Directory.CreateTempSubdirectory("LiraRelease-")

try
    release temp.FullName
finally
    temp.Delete(true)
