module Lira.Tests.PlateMesh

open System
open System.IO
open Xunit
open Lira
open Lira.IO

let private plan () = example "slab.json"
let private slab () = Meshing.slab (plan ()) |> fst

let private errors expected model =
    let report = Audit.model model
    equal "error" (J.str "status" report)
    let actual = J.array "errors" report |> Array.map (J.str "code") |> Set.ofArray

    for code in expected do
        Assert.True(actual.Contains code, $"Нет {code}. {J.encode report}")

let private restraint fixedNode n =
    let rot = if fixedNode then Int 1 else Null
    Arr [| Int n; Null; Null; Int 1; rot; rot; Null; Null |]

[<Fact>]
let ``Плита из 10 на 8 ячеек нумеруется вдоль X и опирается на четыре края`` () =
    let model, groups = Meshing.slab (plan ())
    let report = Audit.model model
    equal "ok" (J.str "status" report)
    // Размеры кратны 0,5 м, площади кратны 0,25 м² и представимы точно.
    equal
        (11 * 9, 10 * 8, 5. * 4., 2 * (10 + 8))
        (J.int "nodeCount" report, J.int "elementCount" report, J.asNum report["areaM2"], J.int "supportCount" report)

    let perimeter =
        [
            for n in 1..99 do
                if n <= 11 || n >= 89 || n % 11 = 0 || n % 11 = 1 then
                    yield n
        ]

    equal (J.ints perimeter, J.ints perimeter) (groups["boundary"], groups["supports"])
    equal (J.list (restraint false) perimeter) model["restraints"]
    equal 80 (J.count "cells" groups)

    for idx, cell in J.array "cells" groups |> Array.indexed do
        let r, c = idx / 10, idx % 10
        let n = 11 * r + c + 1
        let corners = [ n; n + 1; n + 11; n + 12 ]

        equal
            (c + 1, r + 1, idx + 1, J.ints corners)
            (J.int "i" cell, J.int "j" cell, J.int "element" cell, cell["nodes"])

        equal
            (Arr [| Int(idx + 1); Int 11; Str(corners |> List.map string |> String.concat ", ") |])
            ((J.array "elements" model)[idx])

[<Fact>]
let ``На неравномерной сетке снята опора узла 9 и добавлена опора узла 12`` () =
    let spec =
        plan ()
        |> J.update
            [
                "x", J.parse """{"spans":[2,4,3],"origin":-2,"divisions":[1,2,4]}"""
                "y", J.nums [ -1.5; 0.; 3.25 ]
                "supports",
                J.parse
                    """{"edges":{"left":"fixed","top":["Z"]},"nodes":[{"i":4,"j":2,"dofs":"pinned"},{"i":1,"j":2,"dofs":[]}]}"""
            ]

    let model, groups = Meshing.slab spec

    let report =
        Audit.model (Obj [ "systemLabel", Int 3; "tables", model; "units", Obj [ "geometry", Int 0 ] ])

    equal "ok" (J.str "status" report)
    // Площадь по крайним осям. Координаты кратны четверти метра.
    equal ((7. - -2.) * (3.25 - -1.5)) (J.asNum report["areaM2"])

    equal
        [| -2.; 0.; 2.; 4.; 4.75; 5.5; 6.25; 7. |]
        (J.array "axesX" groups |> Array.map (J.get "coordinate" >> J.asNum))

    let ids = [ 1; 12 ] @ [ 17..24 ]
    equal (J.ints ids) groups["supports"]
    equal (J.list (fun n -> restraint (n = 1 || n = 17) n) ids) model["restraints"]

[<Fact>]
let ``Проём 1 на 1 м удаляет 4 ячейки и один узел, опора в центре исключена`` () =
    let spec = plan () |> J.set "openings" (J.parse """[{"i":[3,4],"j":[4,5]}]""")
    let model, groups = Meshing.slab spec
    let report = Audit.model model
    equal "ok" (J.str "status" report)
    equal (19., 98, 76) (J.asNum report["areaM2"], J.count "nodes" model, J.count "elements" model)
    let used = J.array "cells" groups |> Array.collect (J.array "nodes") |> Set.ofArray
    equal (J.array "nodes" model |> Array.map (J.asArray >> Array.head) |> Set.ofArray) used

    let joints =
        J.array "joints" groups
        |> Array.map (fun v -> (J.int "i" v, J.int "j" v), v["node"])
        |> Map.ofArray

    Assert.False(joints.ContainsKey(4, 5))

    let rim =
        [
            for i in 3..5 do
                for j in 4..6 do
                    if (i, j) <> (4, 5) then
                        yield joints[i, j]
        ]

    equal 36 (J.count "supports" groups)

    equal
        (Set.union (Set.ofList rim) (Set.ofArray (J.array "supports" groups)))
        (Set.ofArray (J.array "boundary" groups))

    let supports = J.set "nodes" (J.parse """[{"i":4,"j":5,"dofs":"pinned"}]""") spec["supports"]
    refused "позиция опоры (4, 5)" (fun () -> Meshing.slab (J.set "supports" supports spec))

let private changeCell link =
    let data = slab ()
    let items = J.array "elements" data
    items[0] <- Arr [| Int 1; Int 11; Str link |]
    data

[<Theory>]
[<InlineData("1, 2, 13, 12", "order_or_shape")>]
[<InlineData("1, 1, 12, 13", "invalid_nodes")>]
[<InlineData("2, 3, 13, 14", "duplicate_element")>]
let ``Подмена углов КЭ 11 выявляет перепутанный порядок, повтор узла или дубликат ячейки`` link code =
    changeCell link |> errors [ code ]

[<Fact>]
let ``Расширение первого КЭ на соседнюю ячейку даёт наложение и узел внутри ребра`` () =
    changeCell "1, 3, 12, 14" |> errors [ "overlap"; "hanging_node" ]

[<Fact>]
let ``Опирание по Z вдоль нижней грани допускает свободный поворот плиты вокруг X`` () =
    plan ()
    |> J.set "supports" (J.parse """{"edges":{"bottom":"pinned"}}""")
    |> Meshing.slab
    |> fst
    |> errors [ "free_component" ]

[<Fact>]
let ``Заделка плиты связывает Z, UX и UY, добавление связи X отклоняется`` () =
    let data, _ =
        plan ()
        |> J.set "supports" (J.parse """{"nodes":[{"i":4,"j":2,"dofs":"fixed"}]}""")
        |> Meshing.slab

    equal (Arr [| restraint true 15 |]) data["restraints"]
    equal "ok" (Audit.model data |> J.str "status")
    let row = J.array "restraints" data |> Array.exactlyOne |> J.asArray
    row[1] <- Int 1
    errors [ "invalid_restraint" ] data

[<Fact>]
let ``Аудит различает отсутствующую жёсткость и лишний узел, в том числе совпавший с первым`` () =
    let data = slab ()
    let first = J.array "assignments" data |> Array.head |> J.asArray
    first[1] <- Int 2
    let extra n = J.set "nodes" (Arr(Array.append (J.array "nodes" data) [| J.ints [ 100; n; n; 0 ] |])) data
    extra 8 |> errors [ "unknown_section"; "isolated_node" ]
    extra 0 |> errors [ "coincident_nodes" ]

[<Theory>]
[<InlineData("systemLabel", "2", "Требуется признак схемы 3")>]
[<InlineData("selfWeight", "true", "selfWeight должен быть положительным числом")>]
[<InlineData("x", "[1,0]", "координаты x. Требуется возрастание")>]
[<InlineData("y", "{\"spans\":[2],\"divisions\":-1}", "разбивку y")>]
[<InlineData("stiffnesses", "[]", "одна полная строка жёсткости плиты")>]
[<InlineData("supports", "{\"edges\":{\"top\":[\"X\"]}}", "Допустимы связи Z, UX и UY")>]
[<InlineData("supports", "{}", "Не задано ни одной опоры")>]
[<InlineData("openings", "[{\"i\":[1,10],\"j\":[1,8]}]", "Вырезы удалили всю плиту")>]
[<InlineData("openings", "[{\"i\":[2,11],\"j\":[1,1]}]", "Недопустимый диапазон ячеек [2,11]")>]
[<InlineData("openings",
             "[{\"i\":[3,4],\"j\":[2,2]},{\"i\":[3,4],\"j\":[2,2]}]",
             "Вырезы перекрывают одну и ту же ячейку")>]
let ``Построение плиты указывает причину отказа при ошибках сетки, опор и проёмов`` key json reason =
    refused reason (fun () -> plan () |> J.set key (J.parse json) |> Meshing.slab)

[<Fact>]
let ``Наложение прямоугольников совпадает с попарной проверкой, касание сторон или углов допустимо`` () =
    let rnd = Random 22
    let draw () = float (rnd.Next(-10, 11)) * 1.<m>

    let pair () =
        let a = draw ()
        let mutable b = draw ()

        while a = b do
            b <- draw ()

        min a b, max a b

    for n in List.replicate 100 25 @ List.replicate 40 2 do
        let rects =
            Array.init n (fun i ->
                let x, y = pair (), pair ()
                fst x, snd x, fst y, snd y, ElementId(i + 1))

        let overlaps (a, b, c, d, i) (e, f, g, h, j) = i < j && max a e < min b f && max c g < min d h
        let any = Array.exists (fun r -> Array.exists (overlaps r) rects) rects
        equal any (Geometry.overlaps rects |> Array.isEmpty |> not)

    let touching =
        [|
            0.<m>, 2.<m>, 0.<m>, 3.<m>, ElementId 1
            2.<m>, 4.<m>, 0.<m>, 3.<m>, ElementId 2
            0.<m>, 4.<m>, 3.<m>, 4.<m>, ElementId 3
            4.<m>, 5.<m>, 4.<m>, 5.<m>, ElementId 4
        |]

    equal [||] (Geometry.overlaps touching)
