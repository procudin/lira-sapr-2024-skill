module Lira.Tests.Reports

open System
open System.IO
open System.Text
open System.Text.RegularExpressions
open System.Security.Cryptography
open Xunit
open Lira
open Lira.Cli
open Lira.IO

let private incomplete = "Неполные наборы перемещений или усилий — 1. Пропуски не заменены нулями."

// Единственная балка длиной 4 м, задано число сечений для сверки с выгрузкой.
let private beam count cuts nodes cases =
    use folder = new Folder()

    let model =
        J.parse
            """{"systemLabel":2,"nodes":[[1,0,0,0],[2,4,0,0]],"elements":[[1,10,"1,2"]],
          "units":{"geometry":0,"displacements":2,"force":4,"forceLength":0}}"""
        |> J.update
            [
                "cases", J.list (fun (n, title) -> Arr [| Int n; Str title |]) cases
                "table22", Arr [| J.ints [ 1; count ] |]
            ]

    J.save (folder.File "model.json") model

    let write name header f rows =
        File.WriteAllLines(folder.File name, header :: List.mapi (fun idx x -> f (idx + 1) x) rows)

    write "t.5_1.full.csv" "Id;Code;ЗАГР;СУПЭЛЕМ;УЗЕЛ;X;Z;" (fun idx n -> $"{idx};1;1;0;{n};0;0;") nodes
    write "t.6_1.full.csv" "Id;Code;ЗАГР;СУПЭЛЕМ;ЭЛЕМ;СЕЧ;N;MY;" (fun idx s -> $"{idx};1;1;0;1;{s};0;1;") cuts
    Report.load folder.Path

let private rows key report =
    J.array "groups" report
    |> Array.exactlyOne
    |> J.array key
    |> Array.map J.asArray

let private warnings report = J.array "warnings" report |> Array.map J.asString

[<Fact>]
let ``Все три сечения попадают в отчёт в порядке номеров из перемешанного CSV`` () =
    let report = beam 3 [ 3; 1; 2 ] [ 1; 2 ] [ 1, "Балка" ]
    equal [||] (warnings report)
    equal [| [| Int 1; Int 1 |]; [| Int 1; Int 2 |]; [| Int 1; Int 3 |] |] (rows "f" report |> Array.map (Array.take 2))

[<Fact>]
let ``Пропуск и подмена сечения посторонним номером отражаются в отчёте без подстановки нулей`` () =
    for cuts in [ [ 1 ]; [ 1; 3 ]; [ 1; 2; 4 ] ] do
        let report = beam 3 cuts [ 1; 2 ] [ 1, "Балка" ]
        equal [| incomplete |] (warnings report)
        equal (List.map Int cuts |> Array.ofList) (rows "f" report |> Array.map (fun row -> row[1]))

[<Fact>]
let ``Отсутствующее перемещение узла 2 не подменяется нулём`` () =
    let report = beam 2 [ 1; 2 ] [ 1 ] [ 1, "Балка" ]
    equal [| incomplete |] (warnings report)
    equal [| Int 1 |] (rows "u" report |> Array.map Array.head)

[<Fact>]
let ``Повтор сечения в одном загружении неоднозначен`` () =
    refused "Повтор результата (1, 1, 2)" (fun () -> beam 3 [ 1; 2; 2 ] [ 1; 2 ] [ 1, "Балка" ])

[<Fact>]
let ``Отчёт указывает точный номер пропущенного загружения`` () =
    let report = beam 3 [ 1; 2; 3 ] [ 1; 2 ] [ 1, "Вес"; 2, "Снег" ]
    equal [| "В выгрузке нет результатов для загружений с номерами [2]." |] (warnings report)

[<Fact>]
let ``Текст загружения не закрывает тег с данными, разрешён ровно встроенный сценарий`` () =
    let title = "Вес </script><script>alert(1)</script>\u2028 & @@JS@@"
    let report = beam 2 [ 1; 2 ] [ 1; 2 ] [ 1, title ]
    let page = Report.document report
    Assert.DoesNotContain("Вес </script>", page)

    let payload =
        Regex.Match(page, """(?s)id="payload">(.*?)</script>""").Groups[1].Value
        |> J.parse

    equal title (J.array "groups" payload |> Array.exactlyOne |> J.str "name")
    let scripts = Regex.Matches(page, "(?s)<script>(.*?)</script>")
    equal 1 scripts.Count

    let hash =
        scripts[0].Groups[1].Value
        |> Encoding.UTF8.GetBytes
        |> SHA256.HashData
        |> Convert.ToBase64String

    Assert.Contains($"default-src 'none'; script-src 'sha256-{hash}'", page)

let private options (dir: Folder) =
    {
        File = dir.File "frame.lir"
        Results = dir.File "results"
        Plan = None
        Rsu = false
        Rsn = false
        Snapshot = true
        Reactions = true
        Report = true
        Archive = false
    }

let private prepare (dir: Folder) =
    let target = options dir
    Directory.CreateDirectory target.Results |> ignore

    for path in Directory.GetFiles Hinged.fixture do
        let name = Files.leaf path
        let folder = if name = "plan.json" then dir.Path else target.Results
        File.Copy(path, Path.Combine(folder, name))

    Solve.configure (Some(dir.File "plan.json")) [] target

[<Fact>]
let ``По плану выбираются оба вида сочетаний и создаются согласованные файлы проверки и отчёта`` () =
    use folder = new Folder()
    let opts = prepare folder
    equal (true, true) (opts.Rsu, opts.Rsn)
    let fields, problems = Solve.postprocess opts
    equal [] problems
    let output = Obj fields
    equal "ok" (J.str "status" output["verification"])
    equal "ok" (J.str "status" output["reactions"])
    equal 13 (J.int "groups" output["report"])
    let report = Report.load opts.Results
    equal (Str "ok", J.empty) (report["reaction"], report["warnings"])
    equal 11 (J.count "loads" report)
    equal 12 (J.array "groups" report |> Array.filter (J.has "r") |> Array.length)
    let existing = J.str "file" output["report"]
    let hash = Files.hash existing
    refused "уже существует" (fun () -> Report.save opts.Results existing)
    equal hash (Files.hash existing)

[<Fact>]
let ``Отчёт указывает расчёт по загружениям только для перепроверенного РСН`` () =
    use folder = new Folder()
    let opts = prepare folder
    let _, problems = Solve.postprocess opts
    equal [] problems
    let path = Path.Combine(opts.Results, "reactions.json")
    let data = J.read path
    let items = J.array "rsn" data
    let chosen = J.int "id" items[0]
    items[0] <- J.set "source" (Str "superposition_6") items[0]
    J.atomic path (J.set "rsn" (Arr items) data)
    let report = Report.load opts.Results

    let highlighted =
        J.array "groups" report
        |> Array.filter (J.has "reactionSource")
        |> Array.exactlyOne

    equal
        ("rsn", chosen, Str "superposition_6")
        (J.str "mode" highlighted, J.int "id" highlighted, highlighted["reactionSource"])

    Assert.Contains("Реакции пересчитаны по загружениям таблицы 6", Report.document report)

[<Fact>]
let ``Ошибки реакции и суперпозиции сохраняются в отчёте, ошибочные реакции не показываются`` () =
    use folder = new Folder()
    let opts = prepare folder
    let path = Path.Combine(opts.Results, "tbl02.6_1.full.csv")
    let text = File.ReadAllText path
    Assert.Contains(";-29.41995;", text)
    File.WriteAllText(path, text.Replace(";-29.41995;", ";29.41995;"))
    let _, problems = Solve.postprocess opts

    equal
        [
            "Не подтверждено совпадение с планом. См. check.json."
            "Проверка опорных реакций требует внимания. См. reactions.json."
        ]
        problems

    let report = Report.load opts.Results
    equal (Str "failed", "failed") (report["reaction"], J.str "status" report["check"])
    equal false (J.array "groups" report |> Array.exists (J.has "r"))

[<Fact>]
let ``Явный список сочетаний обязан соответствовать плану, изменение плана на диске останавливает расчёт`` () =
    use folder = new Folder()
    let path = folder.File "plan.json"
    File.Copy(Path.Combine(Hinged.fixture, "plan.json"), path)
    refused "не соответствует плану" (fun () -> Solve.configure (Some path) [ "rsu" ] (options folder))
    let selected = Solve.configure (Some path) [ "rsn"; "rsu" ] (options folder)
    File.AppendAllText(path, " ")
    refused "План изменился" (fun () -> Solve.validate selected)

[<Theory>]
[<InlineData("check")>]
[<InlineData("reactions")>]
[<InlineData("report")>]
let ``После выпуска выгрузки повторная сверка обнаруживает замену CSV даже с теми же числами`` command =
    use folder = new Folder()
    let opts = prepare folder
    let _, problems = Solve.postprocess opts
    equal [] problems
    let path name = Path.Combine(opts.Results, name)
    // Изменился файл перемещений, который в расчёте опор вообще не используется.
    File.AppendAllText(path "tbl01.5_1.full.csv", "\r\n")
    let reason = "изменились после расчёта"

    if command = "report" then
        refused reason (fun () -> Report.load opts.Results)
    else
        let result =
            if command = "check" then
                Check.run (J.read (path "plan.json") |> Plans.validate) opts.Results
            else
                Reactions.run opts.Results

        equal "failed" (J.str "status" result)
        Assert.Contains(reason, J.array "errors" result |> Array.exactlyOne |> J.asString)

[<Theory>]
[<InlineData("intact")>]
[<InlineData("changed")>]
[<InlineData("reserved")>]
let ``Экспорт плана сохраняет манифест исходного расчёта и отказывает при замене снимка`` scenario =
    use dir = new Folder()

    for path in Directory.GetFiles Hinged.fixture do
        if Files.leaf path <> "plan.json" then
            File.Copy(path, dir.File(Files.leaf path))

    Snapshot.sealInputs dir.Path
    let original = Snapshot.capture dir.Path

    let output =
        dir.File(
            if scenario = "reserved" then
                "plan.json"
            else
                "my-plan.json"
        )

    let export () = Export.plan dir.Path output "kN"

    match scenario with
    | "changed" ->
        File.AppendAllText(dir.File "readback.json", " ")
        refused "изменились после расчёта" export
        Assert.False(File.Exists output)
    | "reserved" ->
        refused "в состав исходной выгрузки" export
        equal original (Snapshot.capture dir.Path)
    | _ ->
        equal 11 (J.int "loadCount" (export ()))
        equal original (Snapshot.capture dir.Path)
