module Lira.Tests.Combinations

open System
open System.IO
open Xunit
open Lira
open Lira.IO

[<Fact>]
let ``По умолчанию у стержней два концевых сечения`` () = equal [| 2; 2 |] (SolverInput.sections "1; Test/ 2; 2/" 2)

[<Fact>]
let ``Стойки имеют три сечения, пара ригелей из диапазона имеет девять`` () =
    equal [| 3; 9; 9; 3 |] (SolverInput.sections "2; 2/ 4;\n3:1 4 ;\n9:2 - 3 ;/ 8; 1/" 4)

[<Theory>]
[<InlineData("5:4", "Неизвестный диапазон КЭ")>]
[<InlineData("3:3-1", "Неизвестный диапазон КЭ")>]
[<InlineData("3:1-2;9:2", "Повторное назначение числа сечений для КЭ 2")>]
[<InlineData("1:1", "Недопустимый номер")>]
[<InlineData("3:1-2-3", "Неизвестный диапазон КЭ")>]
[<InlineData("5", "Проверьте назначение")>]
let ``Ошибка в задании числа сечений не подменяется настройкой по умолчанию`` entry reason =
    refused reason (fun () -> SolverInput.sections $"4; {entry};/" 3)

[<Fact>]
let ``Знак диапазона РСУ относится ко всем включённым номерам`` () =
    equal [| 1; -2; -3; -4 |] (Csv.includedCases 4 "1 -2...-4")
    equal [| 1; -2; -3; -4 |] (Csv.includedCases 4 "1 -2...4")

[<Theory>]
[<InlineData("1 -1", "номера загружений РСУ")>]
[<InlineData("", "номера загружений РСУ")>]
[<InlineData("3...2", "Недопустимый диапазон")>]
[<InlineData("1...5", "Недопустимый диапазон")>]
[<InlineData("1...-2", "Недопустимый диапазон")>]
let ``В РСУ запрещены повторы, пустой набор и неверные диапазоны`` ids reason =
    refused reason (fun () -> Csv.includedCases 4 ids)

// Консоль вдоль X длиной 2 м, заделка в узле 1. В узле 2 по Z заданы G = 4 тс и Q = −2 тс.
// QZ = P, MY у заделки = −2P. РСН 1,5G − 0,5Q даёт 7 тс. СТ 3 в РСУ даёт G − 0,25Q = 4,5 тс.
let private cantilever (folder: Folder) =
    let write name (contents: string) = File.WriteAllText(folder.File name, contents, Text.UTF8Encoding(true))

    write
        "input.txt"
        """(0/ 2; 2/ 8; 1/ 33; M 1 CM 100 T 1 C 1/ 39; 1: G ; 2: Q ; /)
(1/ 10 1 1 2 /)
(3/ 1 1 /)
(4/ 0 0 0 / 2 0 0 /)
(5/ 1 1 3 5 /)
(6/ 2 0 3 1 1 / 2 0 3 2 2 /)
(7/ 1 4 0 / 2 -2 0 /)
(8/ 0 0 0 0 0 0 0 1.1 1 1 1 1 1 1 / 2 0 1 0 0 0 0 1.2 0 1 .9 .25 .6 0 /)"""

    write "t.39_1.csv" "1;;N загр;;1\n2;;1;(P);1.5\n3;;2;(Pt);-0.5"
    write "t.48_1.csv" "1;;1;G;Постоянная;;+;0;;1.1;1;1;1;1;1;1\n2;;2;Q;Кратковременная;;±;0;;1.2;0;1;.9;.25;.6;0"
    // Пары Z, UY в мм и мрад. 1,5·(−0,8; 0,6) − 0,5·(0,4; −0,3) = (−1,4; 1,05).
    let nodes = "ID;CODE;ЗАГР;СУПЭЛЕМ;УЗЕЛ;X;Y;Z;UX;UY;UZ;W\n"
    let bars = "ID;CODE;ЗАГР;СУПЭЛЕМ;ЭЛЕМ;КОЭ/ТИП КЭ;СЕЧ;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW\n"

    write
        "t.5_1.full.csv"
        (nodes
         + "1;;1;0;1;0;0;0;0;0;0;0\n2;;2;0;1;0;0;0;0;0;0;0\n3;;2;0;2;0;0;.4;0;-.3;0;0\n4;;1;0;2;0;0;-.8;0;.6;0;0")

    write
        "t.23_1.full.csv"
        (nodes.Replace("ЗАГР", "РСН")
         + "1;;1 R;0;1;0;0;0;0;0;0;0\n2;;1 R;0;2;0;0;-1.4;0;1.05;0;0")

    write
        "t.6_1.full.csv"
        (bars
         + "1;;1;0;1;1/10;1;0;0;-8;4;0;0;0;0;0;0\n2;;2;0;1;1/10;1;0;0;4;-2;0;0;0;0;0;0\n"
         + "3;;1;0;1;1/10;2;0;0;0;4;0;0;0;0;0;0\n4;;2;0;1;1/10;2;0;0;0;-2;0;0;0;0;0;0")

    write
        "t.58_1.full.csv"
        (bars.Replace("ЗАГР", "")
         + "1;;1 R;0;1;1/10;1;0;0;-14;7;0;0;0;0;0;0\n2;;1 R;0;1;1/10;2;0;0;0;7;0;0;0;0;0;0")

    write
        "t.8_1.full.csv"
        ("ID;CODE;ЗАГРУЖЕНИЯ;СТ;КРТ;Г;СУПЭЛЕМ;ЭЛЕМ;НС;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW\n"
         + "1;;1 -2;3;1;A;0;1;1;0;0;-9;4.5;0;0;0;0;0;0\n2;;1 -2;3;1;A;0;1;2;0;0;0;4.5;0;0;0;0;0;0")

    write
        "model.json"
        """{"systemLabel":2,"nodes":[[1,0,0,0],[2,2,0,0]],"elements":[[1,10,"1,2"]],"units":{"displacements":2}}"""

    J.parse
        """{"mode":"replace","units":"tf","cases":[
        {"id":1,"name":"G","loads":[{"kind":"node","targets":[2],"axis":"Z","value":4}]},
        {"id":2,"name":"Q","loads":[{"kind":"node","targets":[2],"axis":"Z","value":-2}]}],
        "rsu":[{"case":1,"kind":"P","gamma":1.1,"long":1,"factors":[1,1,1,1,1]},
        {"case":2,"kind":"Pt","gamma":1.2,"long":0,"sign":1,"factors":[1,0.9,0.25,0.6,0]}],
        "rsn":[{"name":"R","factors":[1.5,-0.5]}]}"""
    |> Plans.validate

let private change (folder: Folder) name (oldText: string) newText =
    let path = folder.File name
    let text = File.ReadAllText path
    let n = text.IndexOf(oldText, StringComparison.Ordinal)
    Assert.True(n >= 0, $"Нет {oldText} в {name}")
    File.WriteAllText(path, text.Remove(n, oldText.Length).Insert(n, newText))

[<Fact>]
let ``Для консоли проверяются все компоненты узлов и сечений РСН и усилий РСУ`` () =
    use folder = new Folder()
    let report = Check.verify (cantilever folder) folder.Path
    equal J.empty report["errors"]
    let counts = report["counts"]

    equal
        [ 14; 20; 20; 0 ]
        ([ "nodes_compared"; "sections_compared"; "rsu_comparisons"; "zero_limited" ]
         |> List.map (fun k -> J.int k counts))

[<Fact>]
let ``Неверный знак момента РСН и неверная сила РСУ локализуются в первом сечении`` () =
    use folder = new Folder()
    let plan = cantilever folder
    change folder "t.58_1.full.csv" ";-14;" ";14;"
    change folder "t.8_1.full.csv" ";4.5;" ";4.6;"
    let report = Check.verify plan folder.Path
    equal (1, 1) (J.int "mismatches" report["counts"], J.int "rsu_mismatches" report["counts"])

    let errors =
        J.array "errors" report
        |> Array.map (fun e -> e["point"], e["component"], e["expected"], e["actual"])
        |> Array.sort

    equal
        [|
            J.ints [ 0; 1; 1 ], Str "MY", Num -14., Num 14.
            J.ints [ 0; 1; 1 ], Str "QZ", Num 4.5, Num 4.6
        |]
        errors

[<Fact>]
let ``Отсутствие результата узла 2 в таблице 23 отмечается как пропуск РСН 1`` () =
    use folder = new Folder()
    let plan = cantilever folder
    change folder "t.23_1.full.csv" "2;;1 R;0;2;0;0;-1.4;0;1.05;0;0" ""
    let report = Check.verify plan folder.Path

    equal
        [| Obj [ "point", J.ints [ 0; 2 ]; "missing_cases", J.empty; "missing_rsn", J.ints [ 1 ] ] |]
        (J.array "errors" report)

    equal "failed" (J.str "status" report)

[<Theory>]
[<InlineData("t.39_1.csv", ";-0.5", ";0.5", "Изменился коэффициент РСН 1 для загружения 2")>]
[<InlineData("t.8_1.full.csv", ";1 -2;", ";-1 -2;", "Для загружения 1 не задана перемена знака")>]
[<InlineData("t.48_1.csv", ";±;", ";???;", "РСУ в таблице 48 для загружения 2")>]
[<InlineData("input.txt", "1.2 0 1 .9 .25", "1.2 0 1 .9 .99", "параметры РСУ в документе 8 для загружения 2")>]
[<InlineData("model.json", "[2,2,0,0]", "[2,3,0,0]", "Другие координаты узла 2")>]
[<InlineData("input.txt", "2; 2/", "2; 2/ 4; 3:1;/", "Ожидалось 3, получено 2")>]
[<InlineData("t.6_1.full.csv", ";QY;", ";QZ;", "неверные заголовки таблицы")>]
let ``Искажение матрицы, параметра, геометрии или столбца обнаруживается с указанием причины``
    file
    original
    altered
    reason
    =
    use folder = new Folder()
    let plan = cantilever folder
    change folder file original altered
    refused reason (fun () -> Check.verify plan folder.Path)

[<Fact>]
let ``Ожидаемое перемещение 0,00018 при нуле в таблице 23 допустимо исключительно в мм`` () =
    use folder = new Folder()
    let plan = cantilever folder
    change folder "t.5_1.full.csv" ";0;0;-.8;" ";.00012;0;-.8;"
    let report = Check.verify plan folder.Path
    equal J.empty report["errors"]
    equal 1 (J.int "zero_limited" report["counts"])
    change folder "model.json" "displacements\":2" "displacements\":0"
    let metres = Check.verify plan folder.Path
    equal 1 (J.int "mismatches" metres["counts"])
    equal "X" (J.array "errors" metres |> Array.exactlyOne |> J.str "component")

[<Fact>]
let ``Без снимка узел из документа 4 обязателен даже при пропуске в обеих таблицах`` () =
    use folder = new Folder()
    let plan = cantilever folder
    File.Delete(folder.File "model.json")

    for name in [ "t.5_1.full.csv"; "t.23_1.full.csv" ] do
        let path = folder.File name
        let lines = File.ReadAllLines path |> Array.filter (fun line -> (line.Split ';')[4] <> "2")
        File.WriteAllLines(path, lines)

    refused "(0, 2)" (fun () -> Check.verify plan folder.Path)

[<Fact>]
let ``Совпадение плана и документа 6 не разрешает нагрузку на отсутствующий узел 3`` () =
    use folder = new Folder()
    let plan = cantilever folder
    let q = { plan.Cases[1] with Loads = [| Load.Node(NodeId 3, Concentrated.Force(Axis.Z, -2.<tf>)) |] }
    change folder "input.txt" "2 0 3 2 2 /" "3 0 3 2 2 /"
    refused "Нет узла 3" (fun () -> Check.verify { plan with Cases = [| plan.Cases[0]; q |] } folder.Path)
