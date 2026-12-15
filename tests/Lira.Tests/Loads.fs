module Lira.Tests.Loads

open System.IO
open Xunit
open FsCheck.Xunit
open Lira
open Lira.IO

let private geometry system points nodes : Topology =
    {
        System = system
        Nodes =
            points
            |> List.mapi (fun i (x, y, z) -> NodeId(i + 1), Vector.make (x * 1.<m>) (y * 1.<m>) (z * 1.<m>))
            |> Map.ofList
        Elements = Map.ofList [ ElementId 7, ((if system = 3 then 11 else 10), Array.map NodeId nodes) ]
    }

let private bar = geometry 2 [ 0., 0., 0.; 3., 0., 4. ] [| 1; 2 |]
let private plate = geometry 3 [ 5., 6., 0.; 8., 6., 0.; 5., 8., 0.; 8., 8., 0. ] [| 1; 2; 3; 4 |]

let private expand geom loads =
    let plan =
        J.parse (
            """{"mode":"replace","units":"kN","cases":[{"id":1,"name":"Q","loads":["""
            + loads
            + """]}]}"""
        )
        |> Plans.validate

    Plans.checkGeometry geom plan

    Load.rows plan
    |> Array.map (fun r -> r.Target, r.Code, r.Direction, r.Case, r.Values)

[<Fact>]
let ``Сила в конце наклонного стержня 3 на 4 м, момент и интенсивности сохраняют оси, единицы и знак`` () =
    // Точные кратные 9,80665 кН/тс исключают погрешность преобразования.
    let rows =
        expand
            bar
            """
        {"kind":"node","targets":[1,2],"axis":"MY","value":-19.6133},
        {"kind":"uniform","targets":[7],"axis":"Z","system":"local","value":4.903325},
        {"kind":"point","targets":[7],"axis":"Z","at":5,"value":-9.80665},
        {"kind":"trapezoid","targets":[7],"axis":"Z","at":0.5,"end":4,"value":0,"endValue":-19.6133,"system":"local"}"""

    equal
        [|
            1, 0, 5, CaseId 1, [| -2.; 0. |]
            2, 0, 5, CaseId 1, [| -2.; 0. |]
            7, 6, 3, CaseId 1, [| 0.5; 0.; 0.; 0. |]
            7, 15, 3, CaseId 1, [| -1.; 5.; 0.; 0. |]
            7, 7, 3, CaseId 1, [| 0.; 0.5; -2.; 4. |]
        |]
        rows

[<Fact>]
let ``Давление переводится в тс на м², сила в тс, локальная точка сохраняется в м`` () =
    let rows =
        expand
            plate
            """
        {"kind":"pressure","targets":[7],"axis":"Z","value":19.6133},
        {"kind":"platePoint","targets":[7],"axis":"Z","x":2.5,"y":1,"value":-4.903325}"""

    equal [| 7, 16, 3, CaseId 1, [| 2.; 0.; 0.; 0. |]; 7, 15, 3, CaseId 1, [| -0.5; 2.5; 1.; 0. |] |] rows

[<Theory>]
[<InlineData("node", "3", "Z", "", "Нет узла 3")>]
[<InlineData("uniform", "7,7", "Z", "", "уникальных номеров")>]
[<InlineData("pressure", "7", "Z", "", "плиты КЭ 11")>]
[<InlineData("node", "1", "Y", "", "вне плоскости XZ")>]
[<InlineData("point", "7", "Z", ",\"at\":-0.01", "at вне диапазона")>]
[<InlineData("point", "7", "Z", ",\"at\":5.01", "вне длины стержня 7")>]
[<InlineData("trapezoid", "7", "Z", ",\"at\":1,\"end\":1,\"endValue\":0", "больше первой")>]
[<InlineData("trapezoid", "7", "Z", ",\"at\":2,\"end\":5.01,\"endValue\":1", "вне длины стержня 7")>]
[<InlineData("trapezoid", "7", "X", ",\"system\":\"local\",\"at\":0,\"end\":5,\"endValue\":0", "направление трапеции")>]
let ``Для рамы XZ запрещены неверные цели, привязки и оси`` kind targets axis extra reason =
    let data = sprintf """{"kind":"%s","targets":[%s],"axis":"%s","value":1%s}""" kind targets axis extra
    refused reason (fun () -> expand bar data)

[<Theory>]
[<InlineData(0, 1)>]
[<InlineData(3, 1)>]
[<InlineData(1, 0)>]
[<InlineData(1, 2)>]
[<InlineData(6, 7)>]
let ``Точка строго внутри прямоугольника 3 на 2 м отсчитывается от угла 5,6`` x y =
    refused "Точка должна быть внутри КЭ 7" (fun () ->
        expand plate (sprintf """{"kind":"platePoint","targets":[7],"axis":"Z","value":1,"x":%d,"y":%d}""" x y))

[<Fact>]
let ``Для РСН требуются все коэффициенты и отсутствие взаимоисключающих загружений`` () =
    let parse values =
        J.parse (
            """{"mode":"replace","units":"tf","cases":[
        {"id":1,"name":"G","loads":[{"kind":"node","targets":[2],"axis":"Z","value":4}]},
        {"id":2,"name":"Q","loads":[{"kind":"node","targets":[2],"axis":"Z","value":-2}]}],
        "rsu":[{"case":1,"kind":"P","group":2,"gamma":1.1,"long":1,"factors":[1,1,1,1,1]},
        {"case":2,"kind":"Pt","group":2,"gamma":1.2,"long":0,"sign":1,"factors":[1,0.9,0.25,0.6,0]}],
        "rsn":[{"name":"R","factors":["""
            + values
            + "]}]}"
        )
        |> Plans.validate

    refused "R требует 2" (fun () -> parse "1")
    refused "из нулей" (fun () -> parse "0,0")
    refused "взаимоисключающие" (fun () -> parse "1,-0.5")
    let plan = parse "0,-0.5"
    equal [| 2.; 0.; 1.; 2.; 0.; 0.; 0.; 1.2; 0.; 1.; 0.9; 0.25; 0.6; 0. |] plan.Rsu[1].Row
    equal [| -2.; 0. |] (Load.rows plan).[1].Values

let private native target =
    Native.parse (
        sprintf "(0/33; M 1 CM 100 T 1 C 1/ 39; 1: G ;/)\n(1/)\n(3/)\n(4/)\n(6/%d 0 3 1 1/)\n(7/1 1 0/)" target
    )

[<Fact>]
let ``Соседние номера 200000 и 200001 не эквивалентны даже при допустимой относительной разнице величин`` () =
    refused "Изменились нагрузки" (fun () -> Native.compare (native 200000) (native 200001))

[<Property(MaxTest = 100)>]
let ``Смена номера цели определяется независимо от его величины`` (n: int) =
    let first = 200000 + int (abs (int64 n) % 2000000000L)
    refused "Изменились нагрузки" (fun () -> Native.compare (native first) (native (first + 1)))
    true

[<Fact>]
let ``Файл нагрузок ЛИРЫ сохраняет приложение жёсткости, кириллицу, BOM и CRLF`` () =
    use folder = new Folder()
    let path = folder.File "Plan.txt"

    let source =
        Native.parse "(0/ 33; M 1 CM 100 T 1 C 1/)\n(1/10 1 1 2/)\n(3/1 1/)\n{13/ABC/}\n(4/0 0 0/3 0 4/)"

    let plan =
        J.parse
            """{"mode":"replace","units":"tf","cases":[{"id":1,"name":"Кран","loads":[{"kind":"node","targets":[2],"axis":"Z","value":1}]}]}"""
        |> Plans.validate

    let body = Native.build "Plan" bar 0 plan source
    Native.write path body
    let bytes = File.ReadAllBytes path
    equal [| 239uy; 187uy; 191uy |] bytes[..2]
    let text = File.ReadAllText path
    Assert.DoesNotContain("\n", text.Replace("\r\n", ""))
    let got = Native.read path
    equal "{13/ABC/}" (got.Text -13)
    equal "Кран" got.Names[CaseId 1]
    equal (Load.rows plan) got.Loads

[<Fact>]
let ``Повтор ключа во вложенном объекте входного плана нельзя игнорировать`` () =
    refused "Дубликат ключа force" (fun () -> J.parse """{"units":{"force":0,"force":4}}""")

let private point magnitude x =
    { Target = 7; Code = 15; Direction = 3; Case = CaseId 1; Values = [| magnitude; x; 0.; 0. |] }

let private input rows = { Blocks = Map.empty; Names = Map.ofList [ CaseId 1, "Q" ]; Loads = rows; RsuRows = [||] }

let private pointPlan mode rows =
    {
        Mode = mode
        Rsu = [||]
        Rsn = [||]
        Cases = [| { Id = CaseId 1; Name = "Q"; Loads = Array.map FrameLoads.decode rows } |]
    }

[<Fact>]
let ``После округления двух сил до 1 тс совпадение проверяется также по координате каждой силы`` () =
    // Формат ЛИРЫ оставляет 6 значащих цифр. Порядок сортировки сил меняется после округления.
    let before = input [| point 1.000003 0.5; point 1.000001 2. |]
    let after = input [| point 1. 0.5; point 1. 2. |]
    equal (Bool true) ((Native.compare before after)["verified"])
    let moved = input [| point 1. 0.5; point 1. 0.5 |]
    refused "Изменились нагрузки" (fun () -> Native.compare before moved)

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Близкие нагрузки требуют взаимно однозначного соответствия независимо от порядка строк`` reverse =
    // При 6 значащих цифрах 1,0000051 тс переходит в 1,00001. В заданном допуске для неё
    // подходят и 1,0 и 1,00001, а для второй подходит только 1,0.
    let before = [| point 1.0000051 1.; point 1. 1. |]
    let rounded = [| point 1. 1.; point 1.00001 1. |]
    let after = input (if reverse then Array.rev rounded else rounded)
    equal 2 (SolverInput.checkPlan after bar (pointPlan ReplaceAll before))
    equal (Bool true) ((Native.compare (input before) after)["verified"])

[<Fact>]
let ``При extend одна сохранённая нагрузка не покрывает две записи плана даже в пределах допуска`` () =
    let plan = pointPlan Extend [| point 1. 1.; point 1.000001 1. |]
    let after = input [| point 1. 1.; point 1. 2.; point 1. 3. |]
    refused "не найдена нагрузка из плана" (fun () -> SolverInput.checkPlan after bar plan)

[<Property(MaxTest = 350)>]
let ``Сопоставление близких сил даёт тот же ответ, что и полный перебор без повторного использования строк``
    (a: int list)
    (b: int list)
    =
    // Сетка с шагом 5·10⁻⁶ тс около 1 тс. При допуске 6·10⁻⁶ соседние значения
    // совместимы, значения через одно — нет. Перебор работает на целых индексах.
    let sample inputs = inputs |> List.truncate 5 |> List.map (fun i -> i % 4)

    let rec possible needed available =
        match needed with
        | [] -> true
        | x :: xs ->
            available
            |> List.indexed
            |> List.exists (fun (i, y) -> abs (x - y) <= 1 && possible xs (List.removeAt i available))

    let rows xs = xs |> List.map (fun i -> point (1. + float i * 5e-6) 1.) |> List.toArray
    let left, right = sample a, sample b
    possible left right = (LoadMatching.tryMissing (rows left) (rows right) |> Option.isNone)
