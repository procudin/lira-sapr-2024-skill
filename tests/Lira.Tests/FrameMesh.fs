module Lira.Tests.FrameMesh

open System
open System.IO
open Xunit
open Lira
open Lira.IO

let private grid label = example $"grid-{label}.json"

let private bars label points connections =
    let restraint =
        if label = 2 then
            "[[1,1,null,1,null,1,null,null]]"
        else
            "[[1,1,1,1,1,1,1,null]]"

    let nodes =
        points
        |> List.mapi (fun idx (x, y, z) -> Arr [| Int(idx + 1); Num x; Num y; Num z |])

    let els =
        connections
        |> List.mapi (fun i (a, b) -> Arr [| Int(i + 1); Int 10; Str $"{a}, {b}" |])

    let props = connections |> List.mapi (fun i _ -> J.ints [ i + 1; 1 ])

    Obj
        [
            "systemLabel", Int label
            "nodes", Arr(Array.ofList nodes)
            "elements", Arr(Array.ofList els)
            "stiffnesses", (grid label)["stiffnesses"]
            "restraints", J.parse restraint
            "assignments", Arr(Array.ofList props)
        ]

let private beam () = bars 2 [ 0., 0., 0.; 3., 0., 0. ] [ 1, 2 ]
let private flags axes data = J.set "restraints" (J.parse axes) data

let private errors expected data =
    let report = Audit.model data
    equal "error" (J.str "status" report)
    let codes = J.array "errors" report |> Array.map (J.str "code") |> Set.ofArray

    for code in expected do
        Assert.True(codes.Contains code, $"Нет {code}. {J.encode report}")

    report

[<Fact>]
let ``Две пространственные диагонали сходятся в середине без узла`` () =
    // У обеих диагоналей середина (2,1,3). Перемычка 2–3 делает граф связным.
    let model = bars 5 [ 0., 0., 0.; 4., 2., 6.; 0., 2., 4.; 4., 0., 2. ] [ 1, 2; 3, 4; 2, 3 ]
    let r = errors [ "crossing" ] model
    equal 1 (J.int "errorCount" r)
    Assert.Contains("1 и 2", J.array "errors" r |> Array.exactlyOne |> J.str "message")

[<Fact>]
let ``Осевой стержень пересекает наклонный в XZ, но проекция скрещивающихся осей не даёт ошибку`` () =
    let model y = bars 5 [ 0., 0., 0.; 4., 0., 4.; 0., y, 2.; 4., y, 2. ] [ 1, 2; 3, 4; 2, 3 ]
    model 0. |> errors [ "crossing" ] |> ignore
    let clear = Audit.model (model 0.01)
    equal "ok" (J.str "status" clear)
    equal 0 (J.int "warningCount" clear)

[<Fact>]
let ``Внутренний узел и нахлёст на наклонной оси видны при обратной нумерации концов`` () =
    let p = [ 0., 0., 0.; 4., 0., 2.; 2., 0., 1.; 2., 0., 4. ]
    bars 2 p [ 2, 1; 3, 4 ] |> errors [ "interior_node" ] |> ignore
    bars 2 p [ 1, 2; 3, 1; 3, 4 ] |> errors [ "overlap"; "interior_node" ] |> ignore

[<Fact>]
let ``Соседние подкосы с общим концом допустимы даже на одной прямой`` () =
    let model = bars 5 [ 0., 0., 0.; 2., 3., 1.; 4., 6., 2.; 5., 4., 0. ] [ 1, 2; 3, 2; 2, 4 ]
    let result = Audit.model model
    equal "ok" (J.str "status" result)
    equal 3 (J.int "skewCount" result)
    equal 0 (J.int "warningCount" result)

[<Fact>]
let ``Проверка пересечений учитывает расстояние между прямыми в пространстве и конечную длину стержней`` () =
    // Векторы (1,1,0) и (0,0,1). Разнос вдоль единичной нормали (1,−1,0)/√2.
    let model gap start =
        let d = gap / sqrt 2.
        bars 5 [ -1., -1., 0.; 1., 1., 0.; d, -d, start; d, -d, 1. ] [ 1, 2; 3, 4; 2, 3 ]

    model 0.9e-7 -1. |> errors [ "crossing" ] |> ignore

    for gap, start in [ 1.1e-7, -1.; 0., 0.5 ] do
        let r = model gap start |> Audit.model
        equal ("ok", 0) (J.str "status" r, J.int "warningCount" r)

[<Fact>]
let ``В ряду из 40 диагоналей каждая встречная диагональ пересекает ровно одну без двойного подсчёта`` () =
    // Соседние панели разнесены вдоль X на 1 м. Внутри идут две диагонали одной плоскости.
    let p =
        [
            for i in 0..39 do
                let x = 3. * float i
                yield! [ x, 0., 0.; x + 2., 2., 2.; x + 2., 0., 0.; x, 2., 2. ]
        ]

    let e =
        [
            for i in 0..39 do
                let k = 4 * i
                yield! [ k + 1, k + 2; k + 3, k + 4 ]
        ]

    let r = bars 5 p e |> Audit.model
    let bad = J.array "errors" r |> Array.filter (fun x -> J.str "code" x = "crossing")
    equal 40 bad.Length
    let messages = bad |> Array.map (J.str "message") |> Set.ofArray

    for i in 0..39 do
        Assert.Contains($"КЭ {2 * i + 1} и {2 * i + 2} пересекаются без общего узла.", messages)

[<Fact>]
let ``Наклонный стержень с изолированным узлом в середине требует разбиения`` () =
    bars 5 [ 0., 0., 0.; 4., 6., 8.; 2., 3., 4. ] [ 1, 2 ]
    |> errors [ "interior_node"; "isolated_node" ]
    |> ignore

[<Theory>]
[<InlineData(2, 18, 19, 38)>]
[<InlineData(5, 32, 40, 106)>]
let ``Разбиение колонн и ригелей сохраняет длины, пути, привязки осей и группы этажей`` label nodes count length =
    // Два этажа 3 м, пролёты 4+6 м, для пространственной рамы ещё 5 м по Y.
    // 3·6+2·10 = 38 м, 6·6+2·(2·10+3·5) = 106 м. Все длины кратны 0,5 м.
    let model, groups = Meshing.frame (grid label)

    let report =
        Audit.model (Obj [ "tables", model; "systemLabel", Int label; "units", Obj [ "geometry", Int 0 ] ])

    equal "ok" (J.str "status" report)

    equal
        (nodes, count, float length)
        (J.int "nodeCount" report, J.int "elementCount" report, J.asNum (J.get "total" report["lengthsM"]))

    let members = J.array "members" groups

    equal
        [| 1..count |]
        ([ "columns"; "beamsX"; "beamsY" ]
         |> List.collect (fun k -> J.array k groups |> Array.map J.asInt |> List.ofArray)
         |> List.sort
         |> Array.ofList)

    equal [| 1..count |] (members |> Array.collect (J.array "elements") |> Array.map J.asInt |> Array.sort)

    for item in members do
        let path = J.array "nodes" item |> Array.map J.asInt
        let elements = J.array "elements" item |> Array.map J.asInt
        equal (path.Length - 1) elements.Length

        for i, e in Array.indexed elements do
            equal (Arr [| Int e; Int 10; Str $"{path[i]}, {path[i + 1]}" |]) ((J.array "elements" model)[e - 1])
            equal (Arr [| Int e; item["section"] |]) ((J.array "assignments" model)[e - 1])
            let level = (J.array "levels" groups)[J.int "level" item]
            Assert.True(J.array (J.str "kind" item) level |> Array.contains (Int e))

    for idx, key in [ 1, "axesX"; 2, "axesY" ] do
        for axis in J.array key groups do
            let expected =
                [|
                    for r in J.array "nodes" model |> Array.map J.asArray do
                        if r[idx] = axis["coordinate"] then
                            yield r[0]
                |]

            equal expected (J.array "nodes" axis |> Array.sort)

[<Fact>]
let ``У смещённой рамы 3 на 2 оси в узле 2 шарнир, в узле 4 опора снята, сечения зависят от этажа`` () =
    let spec = grid 5
    let row = J.array "stiffnesses" spec |> Array.exactlyOne
    let extra = J.asArray row |> Array.copy
    extra[0] <- Int 2
    extra[2] <- Str "#223344"

    let changed =
        spec
        |> J.update
            [
                "stiffnesses", Arr [| row; Arr extra |]
                "origin", J.nums [ -11.; -2.25; 3.2 ]
                "sections", J.parse """{"columns":[1,2],"beamsX":2,"beamsY":1}"""
                "supports",
                J.parse """{"default":"fixed","overrides":[{"i":2,"j":1,"dofs":"pinned"},{"i":1,"j":2,"dofs":[]}]}"""
            ]

    let model, groups = Meshing.frame changed
    equal (Arr [| Int 1; Num -11.; Num -2.25; Num 3.2 |]) (Array.head (J.array "nodes" model))
    let ids = [ 1; 2; 3; 5; 6 ]
    equal (J.ints ids) groups["supports"]

    let expected n =
        let v = if n = 2 then Null else Int 1
        Arr [| Int n; Int 1; Int 1; Int 1; v; v; v; Null |]

    equal (J.list expected ids) model["restraints"]

    for item in J.array "members" groups do
        let section =
            match J.str "kind" item with
            | "columns" -> J.int "level" item
            | "beamsX" -> 2
            | _ -> 1

        equal section (J.int "section" item)

        for e in J.array "elements" item |> Array.map J.asInt do
            equal (J.ints [ e; section ]) ((J.array "assignments" model)[e - 1])

    equal "ok" (Audit.model model |> J.str "status")

[<Fact>]
let ``Консоль вдоль X длиной 3 м образует одну закреплённую компоненту`` () =
    let audit = beam () |> Audit.model
    equal ("ok", 1) (J.str "status" audit, J.int "componentCount" audit)
    equal (Obj [ "min", Num 3.; "max", Num 3.; "total", Num 3.; "count", Int 1 ]) audit["lengthsM"]

[<Fact>]
let ``Свободный стержень и изолированный узел дают две разные ошибки`` () =
    let model = bars 2 [ 0., 0., 0.; 3., 0., 0.; 5., 0., 0.; 8., 0., 0.; 10., 0., 0. ] [ 1, 2; 3, 4 ]
    let report = errors [ "isolated_node"; "free_component" ] model
    equal (2, 1) (J.int "componentCount" report, J.int "isolatedCount" report)

[<Fact>]
let ``Дополнительная связь Z исключает поворот плоской балки на шарнире вокруг Y`` () =
    beam ()
    |> flags "[[1,1,null,1,null,null,null,null]]"
    |> errors [ "rigid_motion" ]
    |> ignore

    let report =
        beam ()
        |> flags "[[1,1,null,1,null,null,null,null],[2,null,null,1,null,null,null,null]]"
        |> Audit.model

    equal "ok" (J.str "status" report)

[<Fact>]
let ``В пространстве две шарнирные опоры на X допускают поворот до закрепления Z вне оси`` () =
    let model = bars 5 [ 0., 0., 0.; 1., 0., 0.; 0., 1., 0. ] [ 1, 2; 1, 3 ]
    let basePins = "[1,1,1,1,null,null,null,null],[2,1,1,1,null,null,null,null]"
    model |> flags ("[" + basePins + "]") |> errors [ "rigid_motion" ] |> ignore

    let report =
        model
        |> flags ("[" + basePins + ",[3,null,null,1,null,null,null,null]]")
        |> Audit.model

    equal "ok" (J.str "status" report)

[<Fact>]
let ``Расстояние до 10 в минус седьмой метра включительно считается совпадением узлов`` () =
    let withLength x = bars 2 [ 0., 0., 0.; x, 0., 0. ] [ 1, 2 ]

    for dx in [ 0.; 4e-8; 1e-7 ] do
        withLength dx |> errors [ "zero_length"; "coincident_nodes" ] |> ignore

    let report = withLength 2e-7 |> Audit.model
    equal "ok" (J.str "status" report)
    equal [| "short_member" |] (J.array "warnings" report |> Array.map (J.str "code"))

[<Theory>]
[<InlineData("elements", "[[1,10,\"1, 2\"],[2,10,\"2, 1\"]]", "duplicate_element")>]
[<InlineData("nodes", "[[1,0,0,0],[2,3,0,0],[2,9,0,0]]", "duplicate_id")>]
[<InlineData("assignments", "[]", "missing_assignment")>]
[<InlineData("assignments", "[[1,2]]", "unknown_section")>]
[<InlineData("assignments", "[[42,1]]", "unknown_element")>]
[<InlineData("elements", "[[1,10,\"1, 99\"]]", "unknown_node")>]
[<InlineData("elements", "[[1,44,\"1, 2\"]]", "unsupported_type")>]
[<InlineData("stiffnesses", "[[1,0,null,null,\"\",null,null,null,null]]", "invalid_section")>]
[<InlineData("restraints", "[[1,1,1,1,null,null,null,null]]", "inactive_dof")>]
[<InlineData("restraints", "[[1,true,null,1,null,null,null,null]]", "invalid_restraint")>]
[<InlineData("restraints", "[[2,1,null,null,null,null,null,null]]", "free_component")>]
[<InlineData("restraints", "[[3,1,null,1,null,1,null,null]]", "unknown_support")>]
let ``Аудит различает дубли, неверные ссылки, неполные жёсткости и ошибки связей в XZ`` key json code =
    beam () |> J.set key (J.parse json) |> errors [ code ] |> ignore

[<Fact>]
let ``Стержень внутри другого и примыкание к его середине требуют разбиения`` () =
    bars 2 [ 0., 0., 0.; 4., 0., 0.; 2., 0., 0.; 3., 0., 0. ] [ 1, 2; 3, 4 ]
    |> errors [ "overlap" ]
    |> ignore

    bars 2 [ 0., 0., 0.; 4., 0., 0.; 2., 0., 0.; 2., 0., 1. ] [ 1, 2; 3, 4 ]
    |> errors [ "interior_node" ]
    |> ignore

[<Fact>]
let ``Пересечение в трёх координатных плоскостях исчезает при смещении на 0,75 м по нормали`` () =
    for a, b, normal in [ 0, 1, 2; 0, 2, 1; 1, 2, 0 ] do
        let points = Array.init 4 (fun _ -> Array.zeroCreate<float> 3)

        let model () =
            let coords = points |> Array.map (fun p -> p[0], p[1], p[2]) |> Array.toList

            bars 5 coords [ 1, 2; 3, 4 ]
            |> flags "[[1,1,1,1,1,1,1,null],[3,1,1,1,1,1,1,null]]"

        points[0][a] <- -1.
        points[1][a] <- 1.
        points[2][b] <- -2.
        points[3][b] <- 2.
        model () |> errors [ "crossing" ] |> ignore
        points[2][normal] <- 0.75
        points[3][normal] <- 0.75
        equal "ok" (model () |> Audit.model |> J.str "status")

[<Fact>]
let ``Дерево отрезков на 80 наборах находит те же пересечённые вертикали, что и полный перебор`` () =
    let rnd = Random 7
    let draw () = float (rnd.Next(-10, 11)) * 1.<m>

    let lines n =
        Array.init n (fun j ->
            let a = draw ()
            let mutable b = draw ()

            while a = b do
                b <- draw ()

            min a b, max a b, draw (), ElementId(j + 1))

    for _ in 1..80 do
        let h, v = lines 35, lines 23

        let all =
            [
                for lo, hi, x, i in v do
                    for a, b, y, j in h do
                        if a < x && x < b && lo < y && y < hi then
                            yield j, i
            ]
            |> Set.ofList

        let found = Geometry.crossings h v |> Set.ofSeq
        Assert.True(Set.isSubset found all)
        equal (Set.map snd all) (Set.map snd found)

[<Theory>]
[<InlineData("systemLabel", "6", "признаки 2 и 5")>]
[<InlineData("spansX", "[]", "spansX должен содержать")>]
[<InlineData("spansY", "[1]", "Лишние ключи [spansY]")>]
[<InlineData("heights", "[-1]", "Недопустимый шаг в heights")>]
[<InlineData("supports", "[]", "Не задано ни одной опоры")>]
[<InlineData("supports", "[\"Y\"]", "Некорректные связи [\"Y\"]")>]
[<InlineData("divisions", "{\"columns\":-1}", "divisions.columns — целое")>]
[<InlineData("divisions", "{\"beamsX\":[1]}", "divisions.beamsX — целое 1…200 или 2 таких")>]
[<InlineData("sections", "{\"columns\":2,\"beamsX\":1}", "sections.columns — целое 1…1")>]
[<InlineData("selfWeight", "true", "selfWeight должен быть положительным числом")>]
[<InlineData("selfWeight", "\"1,1\"", "selfWeight должен быть положительным числом")>]
[<InlineData("loadValues", "false", "loadValues должен быть 0 или 1")>]
[<InlineData("origin", "[0,1,0]", "Y должен быть нулевым")>]
let ``Построение рамы XZ указывает ошибку конкретного параметра сетки или нагрузки`` key data reason =
    refused reason (fun () -> grid 2 |> J.set key (J.parse data) |> Meshing.frame)

[<Fact>]
let ``Описание длиннее 255 символов и бесконечный пролёт отклоняются`` () =
    refused "до 255 символов" (fun () -> grid 2 |> J.set "description" (Str(String('я', 256))) |> Meshing.frame)
    refused "Неконечное число" (fun () -> grid 2 |> J.set "spansX" (J.nums [ infinity ]) |> Meshing.frame)

[<Fact>]
let ``Сетка 500 на 500 пролётов в 500 этажей отклоняется до создания узлов`` () =
    let many n = J.ints (List.replicate 500 n)
    let spec = grid 5 |> J.update [ "spansX", many 4; "spansY", many 5; "heights", many 3 ]
    refused "Пределы 30000 и 60000" (fun () -> Meshing.frame spec)
