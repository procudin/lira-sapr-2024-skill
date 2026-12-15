module Lira.Tests.Preparation

open System.IO
open Xunit
open Lira.IO

let private targets caseIndex loadIndex (input: StudyInput) =
    let c = (J.array "cases" input.Loads)[caseIndex - 1]
    (J.array "loads" c)[loadIndex - 1] |> J.get "targets"

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Пустые строки таблицы связей не превращают свободный узел в опору при задании 5 кН`` plate =
    let model, expected =
        if plate then
            let data, _ = Meshing.slab (example "slab.json")

            let perimeter =
                [
                    for r in 0..8 do
                        for c in 0..10 do
                            if r = 0 || r = 8 || c = 0 || c = 10 then
                                yield 11 * r + c + 1
                ]

            let free = J.parse """[13,null,"",null,"",null,"",null]"""
            J.set "restraints" (Arr(Array.append (J.array "restraints" data) [| free |])) data, perimeter
        else
            let connections =
                J.parse
                    """[[1,"1","","1","","1","",""],[2,null,"",null,"",null,"",null],[5,1,null,1,null,1,null,null]]"""

            example "frame.json" |> J.set "restraints" connections, [ 1; 5 ]

    let loads =
        J.parse
            """{"mode":"extend","units":"kN","cases":[{"id":1,"name":"Опоры","loads":[{"kind":"node","axis":"Z","value":5,"targets":"supports"}]}]}"""

    let output = Prepare.build "" (Obj [ "model", model; "loads", loads ])

    equal
        (J.ints expected, J.ints expected, expected.Length)
        (output.Groups["supports"], targets 1 1 output, J.int "supportCount" output.Audit)

[<Fact>]
let ``Для четырёх стержней назначаются расчётные сечения и разные концы шарнирного ригеля`` () =
    let model = (Prepare.build "" (example "study-hinged.json")).Model
    equal (J.parse "[[1,3],[2,9],[3,9],[4,3]]") model["designSections"]
    equal (J.parse """[[2,["MY"],[]],[3,[],["MY"]]]""") model["hinges"]

[<Fact>]
let ``Фильтры уровня, оси и участка пролёта разрешаются в номера узлов и КЭ рамы`` () =
    let input = Prepare.build "" (example "study-frame3d.json")
    equal (J.ints [ 7..14 ]) (targets 2 1 input)
    equal (J.ints [ 15..20 ]) (targets 2 2 input)
    equal (J.ints [ 13; 16 ]) (targets 4 1 input)
    equal (J.ints [ 7; 8; 9 ]) (targets 5 2 input)
    equal (J.ints [ 30 ]) (targets 6 1 input)

    let pieces p =
        let filter = Obj [ "group", Str "beamsX"; "i", Int 1; "j", Int 1; "level", Int 1; "piece", p ]
        Targets.resolve input.Groups Targets.Elements filter

    equal ([| 7 |], [| 8 |], [| 7; 8 |]) (pieces (Str "first"), pieces (Int 2), pieces (Str "all"))

[<Fact>]
let ``В плите давление охватывает все 80 ячеек, сила приходится на узел 50, внутри ячейки нагружен КЭ 23`` () =
    let input = Prepare.build "" (example "study-plate.json")
    equal (J.ints [ 1..80 ], J.ints [ 50 ], J.ints [ 23 ]) (targets 2 1 input, targets 3 1 input, targets 4 1 input)

[<Theory>]
[<InlineData("[]", "Пустая")>]
[<InlineData("[1,1]", "неоднозначная")>]
[<InlineData("{\"group\":\"all\",\"i\":1}", "ограничения")>]
[<InlineData("{\"group\":\"beamsX\",\"piece\":3}", "участок")>]
[<InlineData("{\"group\":\"columns\",\"level\":3}", "Пустая")>]
[<InlineData("{\"group\":\"beamsY\",\"i\":0}", "от 1")>]
[<InlineData("\"supports\"", "номера узлов")>]
[<InlineData("\"plates\"", "КЭ плиты")>]
[<InlineData("\"bogus\"", "Неизвестная группа")>]
let ``Ошибочный селектор не подменяется всеми элементами`` text reason =
    let input = Prepare.build "" (example "study-frame3d.json")
    refused reason (fun () -> Targets.resolve input.Groups Targets.Elements (J.parse text))

[<Theory>]
[<InlineData("conflict", "Повтор sections в КЭ 1")>]
[<InlineData("weight", "Пустое загружение 1")>]
[<InlineData("missing", "Нет КЭ 5")>]
[<InlineData("mixed", "Укажите hinges одним способом")>]
[<InlineData("badUnits", "расчётные нагрузки")>]
[<InlineData("extra", "ровно один объект")>]
let ``Неоднозначное задание отвергается при подготовке`` defect reason =
    let baseSpec = example "study-hinged.json"
    let edit f = J.set "model" (f baseSpec["model"]) baseSpec

    let bad =
        match defect with
        | "conflict" ->
            baseSpec
            |> J.set "details" (J.parse """[{"targets":"all","sections":3},{"targets":[1],"sections":4}]""")
        | "weight" -> edit (J.remove [ "selfWeight" ])
        | "missing" -> baseSpec |> J.set "details" (J.parse """[{"targets":[5],"sections":3}]""")
        | "mixed" -> edit (J.set "hinges" J.empty)
        | "badUnits" -> edit (J.set "loadValues" (Int 1))
        | _ -> baseSpec |> J.set "slab" Null

    refused reason (fun () -> Prepare.build "" bad)

[<Fact>]
let ``Удлинение пролёта сохраняет направления и даёт три перемещённых узла, поворот требует перестроения`` () =
    let first = (Prepare.build "" (example "study-hinged.json")).Model
    let second = (Prepare.build "" (example "study-hinged6.json")).Model
    equal (Some [||]) (Prepare.changes first first)
    let patch = Prepare.changes first second |> Option.get
    equal (J.parse "[[3,3,0,3],[4,6,0,3],[5,6,0,0]]") (Arr patch)
    let inclined = J.set "nodes" (J.parse "[[1,0,0,0],[2,0,0,3],[3,3,0,4],[4,6,0,3],[5,6,0,0]]") second
    equal None (Prepare.changes first inclined)
    equal None (Prepare.changes first (J.set "selfWeight" (Int 2) second))
    let plate = (Prepare.build "" (example "study-plate.json")).Model
    equal None (Prepare.changes plate plate)

[<Theory>]
[<InlineData("study")>]
[<InlineData("model")>]
[<InlineData("loads")>]
[<InlineData("groups")>]
[<InlineData("audit")>]
let ``Изменение любого из пяти файлов между подготовкой и расчётом блокирует запуск`` key =
    use dir = new Folder()
    let folder = dir.File "model"
    let hashes = Prepare.build "" (example "study-hinged.json") |> Prepare.save folder
    Prepare.verify folder hashes
    let file = Path.Combine(folder, key + ".json")
    File.AppendAllText(file, " ")
    refused ("Изменился подготовленный файл " + file) (fun () -> Prepare.verify folder hashes)
