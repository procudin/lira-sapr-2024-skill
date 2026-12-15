module Lira.Tests.Equilibrium

open System
open System.IO
open Xunit
open Lira
open Lira.IO

// Консоль вдоль +X длиной 2 м. Заделка в узле 1. В узле 2 FZ = −1 тс.
// На заделку дополнительно действуют FX = −2 тс, MY = −3 тс·м.
let private model =
    J.parse
        """{"nodes":[[1,0,0,0],[2,2,0,0]],"elements":[[1,10,"1, 2"]],
 "restraints":[[1,"1","","1","","1","",""]],"cases":[[1,"Груз"]],"units":{"geometry":0,"force":4,"forceLength":0},
 "systemLabel":2,"table17":[[1,0]],"table22":[[1,2]]}"""

let private source =
    """( 0/ 1; Example/ 2; 2/ 33;M 1 CM 100 T 1 C 1 / )
( 1/ 10 1 1 2/ )
( 4/ 0 0 0 / 2 0 0 / )
( 5/ 1 1 3 5 / )
( 6/ 2 0 3 1 1 / 1 0 1 2 1 / 1 0 5 3 1 / )
( 7/ 1 1 0 / 2 2 0 / 3 3 0 / )"""

let private header = "Id;Code;ЗАГР;КоЭ/Тип КЭ;СУПЭЛЕМ;ЭЛЕМ;СЕЧ;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW;\n"
let private start = "2;1;1;10;0;1;1;0;0;-19.6133;9.80665;0;0;0;0;0;0;\n"
let private finish = "3;1;1;10;0;1;2;0;0;0;9.80665;0;0;0;0;0;0;\n"

let private combined =
    "1;1; 1 (A1);10;0;1;1;0;0;9.80665;-4.903325;0;0;0;0;0;0;\n2;1; 1 (A1);10;0;1;2;0;0;0;-4.903325;0;0;0;0;0;0;\n"

type private Cantilever = { Source: string; Model: Json; Forces: string; Fx: float; Factor: float }
let private beam = { Source = source; Model = model; Forces = start + finish; Fx = 2.; Factor = -0.5 }

let private write (folder: Folder) data =
    let load (target, direction, value) =
        Obj
            [
                "target", Int target
                "direction", Int direction
                "case", Int 1
                "code", Int 0
                "values", J.nums [ value; 0. ]
            ]

    let back =
        Obj
            [
                "units", Str "tf"
                "length", Str "m"
                "names", Obj [ "1", Str "Груз" ]
                "loads", J.list load [ 2, 3, 1.; 1, 1, data.Fx; 1, 5, 3. ]
                "rsn", Arr [| Obj [ "name", Str "Отрицательное"; "factors", J.nums [ data.Factor ] ] |]
            ]

    J.save (folder.File "model.json") data.Model
    J.save (folder.File "readback.json") back
    File.WriteAllText(folder.File "input.txt", data.Source)
    File.WriteAllText(folder.File "T.6_1.full.csv", header + "1;1-S;Груз;\n" + data.Forces)
    File.WriteAllText(folder.File "T.58_1.full.csv", header.Replace("ЗАГР", "") + combined)

let private check data =
    use folder = new Folder()
    write folder data
    Reactions.run folder.Path

// Эталонные числа укладываются в 10 значащих цифр. 1e-12 покрывает только погрешность
// double в кН, кН·м и компонентах повёрнутых осей. На этих масштабах относительной добавки нет.
let private near expected actual =
    Assert.True(abs (expected - actual) <= 1e-12, $"Ожидалось {expected}, получено {actual}.")

let private one key item = J.array key item |> Array.exactlyOne
let private value key item = J.get key item |> J.asNum

let private problem result reason =
    equal "failed" (J.str "status" result)
    Assert.Contains((reason: string), one "errors" result |> J.asString)

[<Fact>]
let ``Силы и пара на заделке участвуют в реакции, РСН с минус 0,5 меняет знак`` () =
    let result = check beam
    equal "ok" (J.str "status" result)
    // FX = 2 тс, FZ = 1 тс, MY = 3 − 1·2 = 1 тс·м по правилу правой руки.
    for group, factor in [ "cases", 1.; "rsn", -0.5 ] do
        let support = one group result |> one "reactions"
        equal 1 (J.int "node" support)

        for key, x in [ "FX", 2.; "FY", 0.; "FZ", 1.; "MX", 0.; "MY", 1.; "MZ", 0. ] do
            near (factor * x * 9.80665) (value key support)

[<Fact>]
let ``Команда реакций выдаёт JSON и нулевой код для проверенной консоли без запуска ЛИРЫ`` () =
    use folder = new Folder()
    write folder beam
    let code, result = cli folder [ "reactions"; "-ResultsDir"; folder.Path ]
    equal 0 code
    equal ("ok", true) (J.str "status" result, J.boolean "input_checked" result)

[<Theory>]
[<InlineData("start", "Группа 1, КЭ 1. Пропуск сечения")>]
[<InlineData("none", "В группе 1 отсутствуют элементы [1]")>]
[<InlineData("repeat", "Повтор сечения 2 у КЭ 1")>]
let ``Потеря конца стержня, всего элемента и повтор сечения различаются`` variant reason =
    let forces =
        match variant with
        | "start" -> start
        | "none" -> ""
        | _ -> start + finish + finish

    problem (check { beam with Forces = forces }) reason

[<Fact>]
let ``Двух сечений недостаточно, если таблица 22 требует три`` () =
    problem
        (check { beam with Model = J.set "table22" (J.parse "[[1,3]]") model })
        "Число сечений в CSV и таблице 22 не совпадает"

[<Fact>]
let ``Число сечений из input проверяется и при отсутствии таблицы 22`` () =
    let altered =
        { beam with
            Source = source.Replace("2; 2/", "2; 2/ 4; 3:1;/")
            Model = J.remove [ "table22" ] model
        }

    problem (check altered) "Число сечений в CSV и input.txt не совпадает"

[<Fact>]
let ``Смена знака MY в заделке нарушает равновесие стержня и рамы`` () =
    let result = check { beam with Forces = start.Replace("-19.6133", "19.6133") + finish }
    equal "failed" (J.str "status" result)
    let errors = one "cases" result |> J.array "errors"
    equal [| "КЭ 1"; "Рама" |] (errors |> Array.map (J.str "where"))

    for issue in errors do
        equal (J.strings [ "MY" ]) issue["components"]
        near (2. * 19.6133) (value "MY" issue["residual"])

[<Fact>]
let ``Ошибка QZ свободного конца обнаруживается даже при общем балансе рамы`` () =
    let entry =
        check { beam with Forces = start + finish.Replace("9.80665", "9.8") }
        |> one "cases"

    equal "failed" (J.str "status" entry)

    let issue =
        J.array "errors" entry
        |> Array.find (fun e -> J.str "where" e = "Свободные компоненты узла 2")

    equal (J.strings [ "FZ" ]) issue["components"]
    near (9.80665 - 9.8) (value "FZ" entry["free_max_abs"])
    near 0. (value "FZ" entry["residual"])

let private hinge column v =
    let row = Array.create 15 (Str "")
    row[0] <- Int 1
    row[column] <- v
    J.set "table15" (Arr [| Arr row |]) model

[<Fact>]
let ``Сверка с input выявляет подмену нагрузки на опоре, угла или шарнира`` () =
    problem (check { beam with Fx = 4. }) "Нагрузки в readback.json и input.txt различаются"

    problem
        (check { beam with Model = J.set "table17" (J.parse "[[1,90]]") model })
        "Угол КЭ 1 не совпадает с input.txt"

    problem (check { beam with Model = hinge 12 (Int 0) }) "Шарниры в model.json и input.txt различаются"

[<Fact>]
let ``Плюс 0,5 при усилиях для минус 0,5 нарушает баланс только в РСН`` () =
    let result = check { beam with Factor = 0.5 }
    equal "ok" (one "cases" result |> J.str "status")
    let entry = one "rsn" result
    equal "failed" (J.str "status" entry)
    near -9.80665 (value "FZ" entry["residual"])
    near (2. * 9.80665) (value "MY" entry["residual"])

[<Theory>]
[<InlineData(2, 12, "ok", 0, 0., 0.)>]
[<InlineData(1, 5, "failed", 2, -19.6133, 9.80665)>]
let ``Шарнир на свободном конце даёт нулевой MY, у заделки противоречит усилиям`` side column status bad first second =
    let result =
        check { beam with Model = hinge column (Int 0); Source = source + $"\n( 2/ 1 {side} 5 0/ )\n" }

    equal status (J.str "status" result)
    equal (2, bad) (J.int "hinge_checks" result["counts"], J.int "hinge_mismatches" result["counts"])
    near (abs first) (value "max_abs_hinge_moment" result)

    for group, expected in [ "cases", first; "rsn", second ] do
        let entry = one group result
        let h = one "hinges" entry
        equal (side, "MY") (J.int "section" h, J.str "component" h)
        near expected (value "moment" h)
        equal (if side = 2 then [||] else [| "Шарнир" |]) (J.array "errors" entry |> Array.map (J.str "where"))

[<Fact>]
let ``Податливый шарнир, жёсткая вставка и другие единицы усилий требуют ручной проверки`` () =
    let verify m (reason: string) =
        let result = check { beam with Model = m }
        equal "review" (J.str "status" result)
        Assert.Contains(reason, one "warnings" result |> J.asString)

    verify (hinge 5 (Num 0.01)) "Допускаются только нулевые вращательные шарниры"

    verify
        (J.set "table14" (J.parse """[[1,1,0,0,0,0,0,"-"]]""") model)
        "table14 КЭ 1. Допускаются только элементы без вставок"

    verify (J.set "units" (J.set "force" (Int 2) model["units"]) model) "Требуются геометрия в м, усилия в кН и кН·м"

let private axes (x, y, z) angle =
    Statics.axes (Vector.make 0.<m> 0.<m> 0.<m>) (Vector.make (x * 1.<m>) (y * 1.<m>) (z * 1.<m>)) (angle * 1.<deg>)
    |> snd

[<Fact>]
let ``При развороте вертикали местная ось Y остаётся против глобальной Y`` () =
    for s in [ -1.; 1. ] do
        let vertical, horizontal = axes (0., 0., 3. * s) 0., axes (0., 3. * s, 0.) 0.
        equal (Vector.make 0. -1. 0., Vector.make s 0. 0.) (vertical.Ey, vertical.Ez)
        equal (Vector.make -s 0. 0., Vector.make 0. 0. 1.) (horizontal.Ey, horizontal.Ez)

[<Fact>]
let ``Правый поворот на 90 и 30 градусов переводит местную ось Y в сторону Z`` () =
    let checkVector wanted axis = Array.iter2 near wanted (Vector.values axis)
    let a, b = axes (0., 3., 0.) 90., axes (0., 0., 3.) 30.
    checkVector [| 0.; 0.; 1. |] a.Ey
    checkVector [| 1.; 0.; 0. |] a.Ez
    checkVector [| 0.5; -sqrt 3. / 2.; 0. |] b.Ey
    checkVector [| sqrt 3. / 2.; 0.5; 0. |] b.Ez

[<Fact>]
let ``На наклонном КЭ сила вдоль минус z1 даёт FX, FZ и MY, локальная Y требует сверки`` () =
    let geometry, _ = FrameInput.geometry (J.set "nodes" (J.parse "[[1,0,0,0],[2,4,0,3]]") model)
    let force = { Target = 1; Code = 5; Direction = 3; Case = CaseId 1; Values = [| 1.; 1.; 0.; 0. |] }
    let warnings = ResizeArray<string>()
    let load = FrameLoads.resolve geometry force warnings.Add |> Array.exactlyOne
    // Треугольник 3–4–5. Сила 1 тс перпендикулярна плечу 1 м.
    Array.iter2 near [| 0.6 * 9.80665; 0.; -0.8 * 9.80665; 0.; 9.80665; 0. |] (Statics.values load.Action)
    equal [] (List.ofSeq warnings)
    FrameLoads.resolve geometry { force with Direction = 2 } warnings.Add |> ignore
    equal [ "КЭ 1. Этот тип местной нагрузки не проверен на выгрузке ЛИРЫ." ] (List.ofSeq warnings)

[<Fact>]
let ``Трапеция от плюс 3 до минус 3 тс на метр на участке 2 м даёт нулевую силу и пару минус 2 тс·м`` () =
    let geometry, _ = FrameInput.geometry model
    let force = { Target = 1; Code = 17; Direction = 3; Case = CaseId 1; Values = [| 3.; 0.; -3.; 2. |] }
    let result = FrameLoads.resolve geometry force failwith |> Array.map _.Action |> Statics.sum
    // Интеграл x·(3 − 3x) по [0, 2] даёт MY = −2 тс·м.
    Array.iter2 near [| 0.; 0.; 0.; 0.; -2. * 9.80665; 0. |] (Statics.values result)
