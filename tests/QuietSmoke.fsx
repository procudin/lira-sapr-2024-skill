// Явный интеграционный тест, только с согласия владельца закрытой ЛИРЫ.
// dotnet fsi --exec tests/QuietSmoke.fsx <lira.exe> <учебная .lir> <loads.json> <новая папка>
open System
open System.IO
open System.Diagnostics
open System.Security.Cryptography
open System.Text
open System.Text.Json

let private read property (v: JsonElement) = v.GetProperty(property: string)
let private status v = (read "status" v).GetString() |> Option.ofObj |> Option.get

let private ensure valid why =
    if not valid then
        failwith why

let private digest path =
    use stream = File.OpenRead path
    SHA256.HashData stream

let private command exe args =
    let info =
        ProcessStartInfo(
            (exe: string),
            UseShellExecute = false,
            RedirectStandardOutput = true,
            StandardOutputEncoding = Encoding.UTF8
        )

    for arg in args do
        info.ArgumentList.Add arg

    use child = Process.Start info |> Option.ofObj |> Option.get
    let stdout = child.StandardOutput.ReadToEnd()
    child.WaitForExit()
    use doc = JsonDocument.Parse stdout
    ensure (child.ExitCode = 0) stdout
    doc.RootElement.Clone()

let private requireClosed session =
    let pid = (read "process" session).GetInt32()
    let started = (read "start" session).GetString() |> Option.ofObj |> Option.get

    let stillHere =
        try
            use p = Process.GetProcessById pid
            string (p.StartTime.ToUniversalTime().Ticks) = started && not p.HasExited
        with :? ArgumentException ->
            false

    ensure (not stillHere) $"После изолированного расчёта остался процесс ЛИРЫ {pid}."

    ensure
        ((read "isolated" session).GetBoolean() && (read "closed" session).GetBoolean())
        "Нет подтверждения изоляции и выхода."

let private run exe model plan folder =
    let state () = command exe [ "status"; "-UiMode"; "Quiet" ]
    ensure ((read "isolatedReady" (state ())).GetBoolean()) "ЛИРА уже запущена. Не закрывайте чужие документы."
    ensure (not (Path.Exists folder)) "Требуется новый каталог теста."
    let hash = digest model
    let tag = "TestQ_" + Guid.NewGuid().ToString("N").Substring(0, 8) + ".lir"
    let output, results = Path.Combine(folder, tag), Path.Combine(folder, "results")

    let result =
        command
            exe
            [
                "solve"
                "-UiMode"
                "Quiet"
                "-Path"
                model
                "-Spec"
                plan
                "-OutFile"
                output
                "-ResultsDir"
                results
                "-Scratch"
                folder
                "-Report"
                "-Reactions"
            ]

    ensure (hash = digest model) "Изменился исходник."

    ensure
        (status result = "ok"
         && status (read "verification" result) = "ok"
         && status (read "reactions" result) = "ok")
        "Реакции, выбранные сочетания или сам расчёт не подтверждены."

    ensure (File.Exists(Path.Combine(results, "report.html"))) "Нет отчёта."
    requireClosed (read "session" result)
    printfn "Изолированный расчёт, сверка нагрузок и реакций, завершение процесса подтверждены. %s" results

match fsi.CommandLineArgs[1..] with
| [| exe; model; plan; folder |] -> run exe model plan folder
| [| "--check-receipt"; path |] ->
    use receipt = JsonDocument.Parse(File.ReadAllText path)
    receipt.RootElement |> read "reply" |> read "session" |> requireClosed
| _ -> failwith "Укажите путь к lira.exe, учебную раму, план и новый каталог теста."
