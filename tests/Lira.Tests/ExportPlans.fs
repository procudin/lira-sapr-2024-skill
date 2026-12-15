module Lira.Tests.ExportPlans

open System.IO
open Xunit
open Lira
open Lira.IO

/// Два стержня по 2 м. У первого два повтора веса, у второго три.
let private sample () =
    let model =
        J.parse
            """
      {"systemLabel":2,"version":"2024.2.3.0","loadValues":0,
       "nodes":[[1,0,0,0],[2,2,0,0],[3,4,0,0]],"elements":[[1,10,"1,2"],[2,10,"2,3"]],
       "cases":[[1,"Собственный вес","","Постоянное ( P)",""],[2,"Дополнительная","","Кратк. доминир.2 ( Pt2)",""]],
       "rsn":[{"name":"Итог","factors":[1,-0.5]}]}"""

    let raw =
        J.parse
            """
      {"units":"tf","length":"m","names":{"1":"СОБСТВЕННЫЙ ВЕС","2":"ДОПОЛНИТЕЛЬНАЯ"},
       "rsuRows":[[0,0,0,0,0,0,0,1.1,1,1,1,1,1,1],[2,0,1,5,0,0,0,1.2,0.35,1,0.9,0.7,0.5,1]]}"""

    let loads =
        [|
            for n in [ 1; 2; 2; 2; 1 ] do
                Obj
                    [
                        "target", Int n
                        "code", Int 16
                        "case", Int 1
                        "direction", Int 3
                        "values", J.nums [ 0.6; 0.; 0.; 0. ]
                    ]
            J.parse """{"target":2,"code":7,"direction":3,"case":2,"values":[-0.1,0.1,0.2,1.5]}"""
            J.parse """{"target":3,"code":0,"direction":5,"case":2,"values":[0.7,0]}"""
            J.parse """{"target":1,"code":6,"direction":3,"case":2,"values":[-0.1,0,0,0]}"""
        |]

    J.set "sha256" (Str(String.replicate 32 "0f")) model,
    raw
    |> J.update [ "sha256", Str(String.replicate 32 "0F"); "loads", Arr loads; "rsn", model["rsn"] ]

let private save (folder: Folder) model raw =
    J.save (folder.File "model.json") model
    J.save (folder.File "readback.json") raw

let private blocked model raw reason =
    use folder = new Folder()
    save folder model raw
    let dest = folder.File "план.json"
    refused reason (fun () -> Export.plan folder.Path dest "tf")
    Assert.False(File.Exists dest)

let private replaceAt key i transform data =
    let rows = J.array key data |> Array.copy
    rows[i] <- transform rows[i]
    J.set key (Arr rows) data

[<Fact>]
let ``План в кН сохраняет повторы, местные оси, привязки и сочетания`` () =
    use folder = new Folder()
    let model, raw = sample ()
    save folder model raw
    let dest = folder.File "план.json"
    let answer = Export.plan folder.Path dest "kN"

    for flag in [ "hashLinked"; "verified"; "fixedLoads" ] do
        equal (Bool true) answer[flag]

    equal (Int 8, Int 6) (answer["loadCount"], answer["groupedLoadCount"])
    let plan = J.read dest
    equal (Str "replace", Str "kN") (plan["mode"], plan["units"])
    let cases = J.array "cases" plan
    equal "Собственный вес" (J.str "name" cases[0])
    // 0,6 тс × 9,80665 кН/тс = 5,88399 кН с конечным десятичным представлением.
    let groups =
        J.array "loads" cases[0]
        |> Array.map (fun x -> Array.sort (J.array "targets" x), x["value"])

    equal [| [| Int 1; Int 2 |], Num 5.88399; [| Int 1; Int 2 |], Num 5.88399; [| Int 2 |], Num 5.88399 |] groups

    let extra =
        J.parse
            """[
      {"kind":"trapezoid","targets":[2],"axis":"Z","value":-0.980665,"system":"local","at":0.1,"end":1.5,"endValue":1.96133},
      {"kind":"node","targets":[3],"axis":"MY","value":6.864655},
      {"kind":"uniform","targets":[1],"axis":"Z","value":-0.980665,"system":"local"}]"""

    Assert.True(J.equal extra (J.get "loads" cases[1]))

    let settings =
        J.parse
            """[
      {"case":1,"kind":"P","sign":0,"group":0,"gamma":1.1,"long":1,"factors":[1,1,1,1,1]},
      {"case":2,"kind":"Pt2","sign":1,"group":5,"gamma":1.2,"long":0.35,"factors":[1,0.9,0.7,0.5,1]}]"""

    Assert.True(J.equal settings plan["rsu"])
    Assert.True(J.equal raw["rsn"] plan["rsn"])

[<Fact>]
let ``Экспорт не заменяет существующий файл даже при верных данных`` () =
    use folder = new Folder()
    let model, raw = sample ()
    save folder model raw
    let dest = folder.File "old.json"
    File.WriteAllText(dest, "old")
    refused "новый выходной файл .json" (fun () -> Export.plan folder.Path dest "tf")
    equal "old" (File.ReadAllText dest)

[<Theory>]
[<InlineData("kg", "file.json", "Допустимы единицы")>]
[<InlineData("tf", "file.txt", "новый выходной файл .json")>]
let ``Неверные единицы и расширение отклоняются до записи плана`` units name reason =
    use folder = new Folder()
    let dest = folder.File name
    refused reason (fun () -> Export.plan folder.Path dest units)
    Assert.False(File.Exists dest)

[<Fact>]
let ``Дублирование units при чтении делает единицы неоднозначными`` () =
    use folder = new Folder()
    let model, raw = sample ()
    J.save (folder.File "model.json") model
    File.WriteAllText(folder.File "readback.json", "{\"units\":\"kN\"," + (J.encode raw).Substring(1))
    refused "Дубликат ключа units" (fun () -> Export.plan folder.Path (folder.File "plan.json") "tf")

[<Fact>]
let ``Архивная пара без режима и хеша помечается предупреждениями`` () =
    use folder = new Folder()
    let model, raw = sample ()
    save folder (J.remove [ "loadValues" ] model) (J.remove [ "sha256" ] raw)
    let reply = Export.plan folder.Path (folder.File "plan.json") "tf"
    equal (Bool false) reply["hashLinked"]
    let text = J.encode reply["warnings"]
    Assert.Contains("отсутствует loadValues", text)
    Assert.Contains("Нет общей контрольной суммы", text)

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``План без РСУ сохраняет РСН при наличии и не создаёт пустых массивов`` withRsn =
    use folder = new Folder()
    let model, raw = sample ()

    let cases =
        J.array "cases" model
        |> J.list (fun row -> J.asArray row |> Array.mapi (fun i x -> if i = 3 then Str "" else x) |> Arr)

    let rsn = if withRsn then model["rsn"] else J.empty
    save folder (model |> J.update [ "cases", cases; "rsn", rsn ]) (raw |> J.update [ "rsuRows", J.empty; "rsn", rsn ])
    let output = folder.File "plan.json"
    Export.plan folder.Path output "tf" |> ignore
    let plan = J.read output
    Assert.False(J.has "rsu" plan)
    equal withRsn (J.has "rsn" plan)

    if withRsn then
        Assert.True(J.equal rsn plan["rsn"])

[<Theory>]
[<InlineData(true, "loadValues", "1", "только расчётные значения нагрузок")>]
[<InlineData(true, "version", "\"2023.2\"", "Требуется выгрузка ЛИРА-САПР 2024")>]
[<InlineData(true, "systemLabel", "4", "только статические схемы 2, 3 и 5")>]
[<InlineData(false, "sha256", "\"FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF\"", "Разные SHA-256")>]
[<InlineData(false, "units", "\"kN\"", "исходные единицы tf и m")>]
[<InlineData(false, "additional", "[]", "Лишние ключи [additional]")>]
[<InlineData(false, "rsn", "[]", "Матрица РСН")>]
[<InlineData(false, "names", "{\"1\":\"Чужой проект\",\"2\":\"Дополнительная\"}", "Различаются имена загружения 1")>]
let ``Смешанные исходники и неподдержанные параметры нельзя объединять`` modelField key data reason =
    let model, raw = sample ()
    let change = J.set key (J.parse data)

    if modelField then
        blocked (change model) raw reason
    else
        blocked model (change raw) reason

[<Theory>]
[<InlineData("nodes")>]
[<InlineData("elements")>]
[<InlineData("cases")>]
let ``Повтор номера нарушает однозначность привязки`` field =
    let model, raw = sample ()
    let a = J.array field model
    blocked (J.set field (Arr(Array.append a a[..0])) model) raw ("Повтор номера 1 в " + field)

[<Theory>]
[<InlineData("rsuRows", 0, 4, "1", "Дополнительные параметры РСУ 1")>]
[<InlineData("rsuRows", 0, 3, "5", "взаимоисключающие")>]
[<InlineData("cases", 1, 3, "\"Длит. доминир.1 ( Pl1)\"", "Не совпадают код и вид РСУ 2")>]
[<InlineData("cases", 1, 3, "\"Особое\"", "Не совпадают код и вид РСУ 2")>]
[<InlineData("cases", 1, 4, "\"extra\"", "Дополнительные параметры загружения 2")>]
[<InlineData("elements", 0, 1, "11", "Для схемы 2 нужен КЭ 10")>]
let ``Противоречие между таблицей и моделью останавливает экспорт`` table row col text reason =
    let model, raw = sample ()

    let change =
        replaceAt table row (J.asArray >> Array.mapi (fun i v -> if i = col then J.parse text else v) >> Arr)

    if table = "rsuRows" then
        blocked model (change raw) reason
    else
        blocked (change model) raw reason

[<Theory>]
[<InlineData(0, "задан вид загружения 1, но документа 8 с РСУ нет")>]
[<InlineData(1, "Неполная таблица РСУ")>]
let ``Для двух известных видов нужны обе строки РСУ`` count reason =
    let model, raw = sample ()
    blocked model (J.set "rsuRows" (J.array "rsuRows" raw |> Array.take count |> Arr) raw) reason

[<Theory>]
[<InlineData(0, "code", "90", "Неподдерживаемый код нагрузки 90")>]
[<InlineData(0, "direction", "2", "Направление Y вне плоскости XZ")>]
[<InlineData(0, "target", "9", "стержень КЭ 10 с номером 9")>]
[<InlineData(0, "case", "5", "Загружение требует целого числа от 1 до 2")>]
[<InlineData(0, "values", "[0.6,1,0,0]", "Неподдерживаемые параметры нагрузки uniform")>]
[<InlineData(0, "values", "[0.123456789012345,0,0,0]", "Не воспроизведены значения исходной нагрузки в тс")>]
[<InlineData(5, "values", "[1,1,2,3]", "Привязка вне длины стержня 2")>]
[<InlineData(6, "values", "[1,2]", "Неподдерживаемые параметры нагрузки node")>]
let ``Непереносимые величины и привязки обнаруживаются до создания плана`` row key text reason =
    let model, raw = sample ()
    blocked model (replaceAt "loads" row (J.set key (J.parse text)) raw) reason

[<Fact>]
let ``Потеря одного повтора обнаруживается даже если совпали остальные значения`` () =
    let _, raw = sample ()
    let all = J.array "loads" raw |> Array.map (Export.decodeRow 2)
    refused "изменилось количество воздействий" (fun () -> Export.verifyRows all all[1..])

[<Fact>]
let ``Нечисловое значение нагрузки нельзя интерпретировать как нулевое`` () =
    use folder = new Folder()
    let model, raw = sample ()
    J.save (folder.File "model.json") model
    File.WriteAllText(folder.File "readback.json", (J.encode raw).Replace("0.6", "NaN"))
    refused "Неверный JSON" (fun () -> Export.plan folder.Path (folder.File "plan.json") "tf")
