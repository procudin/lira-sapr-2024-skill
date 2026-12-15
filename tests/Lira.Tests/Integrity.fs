module Lira.Tests.Integrity

open System
open System.IO
open Xunit
open Lira.IO

/// Все искажения выполняются на отдельных копиях одной полной выгрузки учебной рамы.
let private copyFixture (dir: Folder) =
    for path in Directory.GetFiles Hinged.fixture do
        File.Copy(path, dir.File(Files.leaf path))

    J.read (dir.File "plan.json") |> Plans.validate

let private change (dir: Folder) file update =
    let path = dir.File(file + ".json")
    J.read path |> update |> J.atomic path

let private replace (dir: Folder) file (old: string) (newText: string) =
    let path = dir.File file
    let body = File.ReadAllText path
    Assert.Contains(old, body)
    File.WriteAllText(path, body.Replace(old, newText))

let private failed reason data =
    equal "failed" (J.str "status" data)
    Assert.Contains((reason: string), J.array "errors" data |> Array.exactlyOne |> J.asString)

[<Theory>]
[<InlineData("repeat", "Повтор ID строки РСУ 1")>]
[<InlineData("gap", "Пропуск ID строки РСУ 2")>]
let ``Потеря одного из нескольких сочетаний того же сечения обнаруживается по идентификаторам РСУ`` defect reason =
    use dir = new Folder()
    let plan = copyFixture dir
    let file = dir.File "tbl03.8_1.full.csv"
    let lines = File.ReadAllLines file

    let corrupted =
        if defect = "repeat" then
            lines[2] <- lines[1]
            lines
        else
            Array.removeAt 2 lines

    File.WriteAllLines(file, corrupted)
    Check.run plan dir.Path |> failed reason

[<Theory>]
[<InlineData("tbl05.58_1.full.csv", "G + Q", "имя РСН 1")>]
[<InlineData("tbl02.6_1.full.csv", "СОБСТВЕННЫЙ ВЕС", "имя загружения 1")>]
let ``Реакции не выдаются под противоречащей плану подписью усилий в старом CSV без манифеста`` file before reason =
    use dir = new Folder()
    copyFixture dir |> ignore
    replace dir file before "СНЕГ"
    Reactions.run dir.Path |> failed reason

[<Theory>]
[<InlineData("section", "Стержневая жёсткость")>]
[<InlineData("coincident", "Совпадают координаты")>]
[<InlineData("line", "Нулевая площадь")>]
let ``Передача КЭ 11 через обычный create требует совместимого сечения и ненулевой площади`` defect reason =
    let nodes =
        match defect with
        | "coincident" -> "[[1,0,0,0],[2,4,0,0],[3,0,0,0],[4,4,0,0]]"
        | "line" -> "[[1,0,0,0],[2,4,0,0],[3,5,0,0],[4,7,0,0]]"
        | _ -> "[[1,0,0,0],[2,4,0,0],[3,0,4,0],[4,4,4,0]]"

    let catalog =
        if defect = "section" then
            example "frame.json"
        else
            example "slab.json"

    let spec =
        Obj
            [
                "systemLabel", Int 3
                "nodes", J.parse nodes
                "stiffnesses", catalog["stiffnesses"]
                "elements", J.parse """[[1,11,"1,2,3,4"]]"""
                "assignments", J.parse "[[1,1]]"
            ]

    refused reason (fun () -> Model.validate true spec)

[<Theory>]
[<InlineData("tbl04.23_1.full.csv", "G + Q", "имя РСН 1")>]
[<InlineData("tbl05.58_1.full.csv", "G + Q", "имя РСН 1")>]
[<InlineData("tbl01.5_1.full.csv", "СОБСТВЕННЫЙ ВЕС", "имя загружения 1")>]
[<InlineData("tbl02.6_1.full.csv", "СОБСТВЕННЫЙ ВЕС", "имя загружения 1")>]
let ``Непустое название варианта в CSV не может противоречить плану`` file caption reason =
    use dir = new Folder()
    let plan = copyFixture dir
    replace dir file caption "СНЕГ"
    Check.run plan dir.Path |> failed reason

[<Theory>]
[<InlineData("check", "missing")>]
[<InlineData("check", "empty")>]
[<InlineData("check", "duplicate")>]
[<InlineData("reactions", "missing")>]
[<InlineData("reactions", "empty")>]
[<InlineData("reactions", "duplicate")>]
let ``Каждое назначение должно ссылаться на единственную жёсткость из документа 3`` command defect =
    use dir = new Folder()
    let plan = copyFixture dir
    let header = "1 S0 3e+006 60 40/"

    let expected =
        match defect with
        | "duplicate" ->
            replace dir "input.txt" header (header + " " + header)
            "Повтор жёсткости 1"
        | "empty" ->
            for row in [ header; "0 RO 0.6/"; "0 Mu 0.2/" ] do
                replace dir "input.txt" row ""

            "Нет жёсткости 1"
        | _ ->
            replace dir "input.txt" header "2 S0 3e+006 60 40/"
            "Нет жёсткости 1"

    (if command = "check" then
         Check.run plan dir.Path
     else
         Reactions.run dir.Path)
    |> failed expected

[<Theory>]
[<InlineData("name", "имя загружения 1")>]
[<InlineData("mode", "признак РСУ")>]
[<InlineData("weight", "Нагрузки в readback.json и input.txt различаются")>]
[<InlineData("rsuRows", "Разные строки РСУ")>]
[<InlineData("rsn", "коэффициенты РСН")>]
let ``Сверка плана обнаруживает противоречия снимка и входа решателя, включая прежние нагрузки extend`` defect reason =
    use dir = new Folder()
    let plan = copyFixture dir

    match defect with
    | "name" -> replace dir "readback.json" "СОБСТВЕННЫЙ ВЕС" "ДРУГАЯ НАГРУЗКА"
    | "mode" -> replace dir "input.txt" "8; 1 /" "8; 0 /"
    | "weight" -> replace dir "input.txt" "4 0.6 0 0 0 /" "4 0.4 0 0 0 /"
    | _ -> change dir "readback" (J.set defect J.empty)

    Check.run plan dir.Path |> failed reason

[<Theory>]
[<InlineData("model")>]
[<InlineData("readback")>]
[<InlineData("plan")>]
let ``Пустой список РСН противоречит сочетаниям из других файлов`` field =
    use dir = new Folder()
    copyFixture dir |> ignore
    change dir field (J.set "rsn" J.empty)
    Reactions.run dir.Path |> failed "коэффициенты РСН"

[<Theory>]
[<InlineData("validate")>]
[<InlineData("study")>]
[<InlineData("edit")>]
let ``Плитная жёсткость не подходит для стержня КЭ 10`` command =
    let model = example "frame.json"
    let plate = (example "slab.json")["stiffnesses"]
    let bad = J.set "stiffnesses" plate model

    match command with
    | "study" ->
        let input = Obj [ "model", bad; "loads", (example "study-hinged.json")["loads"] ]
        refused "Некорректная строка жёсткости" (fun () -> Prepare.build "" input)
    | "edit" ->
        let original = Model.validate true model
        let map = original.Tables |> Map.add (Lira.InputTable 9) (J.toRows plate)
        let patch = J.parse """{"assignments":[[2,1]]}""" |> Model.validate false
        refused "Плитная жёсткость" (fun () -> Lira.Tables.prepareEdit 2 map patch)
    | _ -> refused "Плитная жёсткость" (fun () -> Model.validate true bad)

[<Theory>]
[<InlineData("create")>]
[<InlineData("edit")>]
let ``Ненулевой Y узла XZ отклоняется и при создании, и при перемещении`` command =
    let model = example "frame.json"
    let row = J.parse "[3,2,5,3]"

    if command = "edit" then
        let original = Model.validate true model
        let patch = Obj [ "nodes", Arr [| row |] ] |> Model.validate false
        refused "вне плоскости XZ" (fun () -> Lira.Tables.prepareEdit 2 original.Tables patch)
    else
        (J.array "nodes" model)[2] <- row
        refused "вне плоскости XZ" (fun () -> Model.validate true model)

[<Fact>]
let ``Перенос узла плиты из плоскости XY отклоняется до Apply`` () =
    let model, _ = Meshing.slab (example "slab.json")
    let target = Model.validate true model
    let patch = J.parse """{"nodes":[[6,2.5,0,0.2]]}""" |> Model.validate false
    refused "вне плоскости XY" (fun () -> Lira.Tables.prepareEdit 3 target.Tables patch)

let private inactiveSupport dir =
    change dir "model" (fun data ->
        let table = J.array "restraints" data
        (J.asArray table[0])[2] <- Str "1"
        data)

    replace dir "input.txt" "1 1 3 5 /" "1 1 2 3 5 /"

[<Theory>]
[<InlineData("check")>]
[<InlineData("reactions")>]
let ``Связь Y в раме XZ недопустима даже при совпадении снимка и входа решателя`` command =
    use dir = new Folder()
    let plan = copyFixture dir
    inactiveSupport dir

    let report =
        if command = "check" then
            Check.run plan dir.Path
        else
            Reactions.run dir.Path

    report |> failed "неактивная связь Y"

[<Fact>]
let ``Восстановление реакций отказывает силе вдоль Y в заделке плоской рамы XZ`` () =
    use dir = new Folder()
    copyFixture dir |> ignore
    replace dir "input.txt" "1 16 3 4 1 /" "1 0 2 2 1 / 1 16 3 4 1 /"
    let extra = J.parse """{"target":1,"code":0,"direction":2,"case":1,"values":[1.01972,0]}"""
    change dir "readback" (fun raw -> J.set "loads" (Arr(Array.append [| extra |] (J.array "loads" raw))) raw)
    Reactions.run dir.Path |> failed "вне плоскости XZ"

[<Fact>]
let ``Ввод рамы XZ с неактивной опорой Y не передаётся в COM даже при прямом create`` () =
    let model = example "frame.json"
    let changed = J.set "restraints" (J.parse "[[1,1,1,1,null,1,null,null]]") model
    refused "неактивная связь Y" (fun () -> Model.validate true changed)

[<Theory>]
[<InlineData("title")>]
[<InlineData("hash")>]
[<InlineData("case")>]
[<InlineData("rsn")>]
let ``Совпадение числа опор в двух рамах не разрешает показывать реакции другой модели или группы`` field =
    use dir = new Folder()
    copyFixture dir |> ignore
    let result = Reactions.run dir.Path
    equal "ok" (J.str "status" result)

    let other =
        match field with
        | "title" -> result |> J.remove [ "sha256"; "inputsHash" ] |> J.set "model" (Str "Other6m")
        | "hash" -> result |> J.set "sha256" (Str(String.replicate 64 "F"))
        | _ ->
            let key = if field = "case" then "cases" else "rsn"
            let groups = J.array key result
            groups[0] <- J.set "name" (Str "Другое загружение") groups[0]
            result

    J.save (dir.File "reactions.json") other
    let report = Report.load dir.Path
    equal (Str "failed", false) (report["reaction"], J.array "groups" report |> Array.exists (J.has "r"))
    Assert.Contains("reactions.json", J.array "warnings" report |> Array.map J.asString |> String.concat " ")

[<Fact>]
let ``Замена CSV после расчёта не позволяет показывать прежний успешный статус сверки или реакции`` () =
    use dir = new Folder()
    let plan = copyFixture dir
    J.save (dir.File "check.json") (Check.run plan dir.Path)
    J.save (dir.File "reactions.json") (Reactions.run dir.Path)
    replace dir "tbl02.6_1.full.csv" ";-29.41995;" ";29.41995;"
    let report = Report.load dir.Path
    equal ("failed", Str "failed") (J.str "status" report["check"], report["reaction"])
    Assert.False(J.array "groups" report |> Array.exists (J.has "r"))
    Assert.Contains("изменились", J.array "warnings" report |> Array.map J.asString |> String.concat " ")

[<Theory>]
[<InlineData("nodes", "Неполный снимок model.json")>]
[<InlineData("assignments", "Неполные назначения жёсткостей")>]
[<InlineData("loadValues", "расчётные значения нагрузок")>]
[<InlineData("restraints", "Недопустимый признак связи")>]
[<InlineData("table22", "Число сечений в таблице 22")>]
let ``Повреждённый снимок задания не даёт пропустить часть сверок с входом решателя`` field reason =
    use dir = new Folder()
    let plan = copyFixture dir

    match field with
    | "nodes" -> change dir "model" (J.remove [ "nodes" ])
    | "loadValues" -> change dir "model" (J.set "loadValues" (Int 1))
    | "restraints" ->
        change dir "model" (fun data ->
            let table = J.array "restraints" data
            (J.asArray table[0])[1] <- Int 2
            data)
    | _ -> change dir "model" (J.set field J.empty)

    Check.run plan dir.Path |> failed reason

[<Theory>]
[<InlineData("1000000000 16 3 4 1", "стержень КЭ 10 с номером 1000000000")>]
[<InlineData("1 61 3 4 1", "тип нагрузки 61")>]
[<InlineData("1 16 2 4 1", "вне плоскости XZ")>]
[<InlineData("1 16 0 4 1", "код направления 0")>]
let ``При extend проверяется также сохранённая нагрузка собственного веса, не перечисленная в плане`` row reason =
    use dir = new Folder()
    let plan = copyFixture dir
    replace dir "input.txt" "1 16 3 4 1 /" (row + " /")
    Check.run plan dir.Path |> failed reason

[<Theory>]
[<InlineData("model")>]
[<InlineData("readback")>]
[<InlineData("plan")>]
[<InlineData("input")>]
let ``Реакции не выдаются под названием другого загружения даже при правильных числах`` file =
    use dir = new Folder()
    copyFixture dir |> ignore

    match file with
    | "model"
    | "plan" -> replace dir (file + ".json") "Собственный вес" "Другая нагрузка"
    | "readback" -> replace dir "readback.json" "СОБСТВЕННЫЙ ВЕС" "ДРУГАЯ НАГРУЗКА"
    | _ -> replace dir "input.txt" "СОБСТВЕННЫЙ ВЕС" "ДРУГАЯ НАГРУЗКА"

    Reactions.run dir.Path |> failed "имя загружения 1"

[<Fact>]
let ``Подмена подписи в таблице 25 блокирует сверку сочетаний`` () =
    use dir = new Folder()
    let plan = copyFixture dir
    replace dir "model.json" "Собственный вес" "Другая нагрузка"
    Check.run plan dir.Path |> failed "имя загружения 1"

[<Fact>]
let ``Подмена названия РСН не переносит результат с правильными коэффициентами в другую строку отчёта`` () =
    use dir = new Folder()
    copyFixture dir |> ignore
    replace dir "plan.json" "G + Q" "Другое сочетание"
    Reactions.run dir.Path |> failed "имя РСН 1"

[<Theory>]
[<InlineData("reactions")>]
[<InlineData("check")>]
[<InlineData("report")>]
let ``Выгрузки с разными SHA-256 не образуют подтверждённую пару при совпадающих числах`` command =
    use dir = new Folder()
    let plan = copyFixture dir
    change dir "readback" (J.set "sha256" (Str(String.replicate 64 "F")))

    match command with
    | "reactions" -> Reactions.run dir.Path |> failed "Разные SHA-256"
    | "check" -> Check.run plan dir.Path |> failed "Разные SHA-256"
    | _ -> refused "Разные SHA-256" (fun () -> Report.load dir.Path)

[<Theory>]
[<InlineData("1 15 3 8 1", "8 0.6 -1 0 0 /", "Привязка вне длины стержня 1")>]
[<InlineData("1 17 3 8 1", "8 0.6 2 0.2 1 /", "Проверьте участок трапеции")>]
let ``Отрицательное расстояние или обратный участок в ранее записанной нагрузке требуют отказа`` row values reason =
    use dir = new Folder()
    let plan = copyFixture dir
    replace dir "input.txt" "1 16 3 4 1 /" (row + " /")
    replace dir "input.txt" "4 0.6 0 0 0 /" ("4 0.6 0 0 0 / " + values)
    Check.run plan dir.Path |> failed reason
