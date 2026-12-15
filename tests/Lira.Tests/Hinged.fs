module Lira.Tests.Hinged

open System
open System.IO
open Xunit
open Lira
open Lira.IO

// Обезличенная выгрузка собственного примера study-hinged.json из ЛИРА-САПР 2024.2.3.0.
// При заданном LIRA24_HINGED_RESULTS сверить также свежий расчёт тем же эталоном.
let fixture = Path.Combine(AppContext.BaseDirectory, "Fixtures", "Hinged")

// Шарнирный ригель 4 м вдоль +X. Нагрузки направлены вниз, реакции положительны вверх.
// MY положителен при растяжении нижних волокон, QZ = dMY/dx.
// Интегралы q и x·q по левой отсечённой части, независимо от алгоритма разбивки нагрузок.
let private reference case (x: float<m>) right =
    let loadTo t includePoint =
        match case with
        | 2 -> 5.<kN / m> * t, 5.<kN / m> * t * t / 2.
        | 3
        | 6 ->
            let force, a = if case = 3 then 10.<kN>, 2.<m> else 6.<kN>, 1.<m>

            if t > a || (t = a && includePoint) then
                force, force * a
            else
                0.<kN>, 0.<kN m>
        | 7 ->
            let a, k = 2.25<m>, 4.<kN / m> / 1.5<m>
            let z = min 1.5<m> (max 0.<m> (t - a))
            let p = 2.<kN / m> * z + k * z * z / 2.
            p, a * p + 1.<kN / m> * z * z + k * z * z * z / 3.
        | _ -> failwith "Нет аналитической нагрузки"

    let total, moment = loadTo 4.<m> true
    let rb = moment / 4.<m>
    let ra = total - rb
    let load, first = loadTo x right
    ra, rb, ra * x - (x * load - first), ra - load

let private verify folder =
    let result = Reactions.run folder
    Assert.True((J.str "status" result = "ok"), J.encode result)

    for kind, count in [ "cases", 7; "rsn", 5 ] do
        let groups = J.array kind result
        equal [| 1..count |] (groups |> Array.map (J.int "id") |> Array.sort)

        for group in groups do
            let positions =
                J.array "hinges" group
                |> Array.map (fun h -> J.int "element" h, J.int "section" h, J.str "component" h)

            equal [| 2, 1, "MY"; 3, 9, "MY" |] (Array.sort positions)

    let byCase = J.array "cases" result |> Array.map (fun c -> J.int "id" c, c) |> Map.ofArray

    let data =
        [
            for row in Csv.read folder (CsvTable 6) BarForce true do
                if not row.Heading then
                    let key = Csv.id row["ЗАГР"], Csv.id row["ЭЛЕМ"], Csv.id row["СЕЧ"]
                    yield key, (number row["MY"] * 1.<kN m>, number row["QZ"] * 1.<kN>)
        ]

    let table = Map.ofList data

    let required =
        [
            for i in 1..7 do
                for e, n in [ 1, 3; 2, 9; 3, 9; 4, 3 ] do
                    for s in 1..n -> i, e, s
        ]

    equal (List.length required) data.Length
    equal required (List.ofSeq table.Keys)
    let mutable compared = 0
    // Округление 10 кН до 1,01972 тс даёт до 5e-5 кН или кН·м при L/4 = 1 м.
    // Ещё 1e-5 оставлено на младший разряд CSV. Абсолютный допуск применим и у нуля.
    let check tag (tolerance: float<'u>) (actual: float<'u>) (expected: float<'u>) =
        Assert.True((abs (actual - expected) <= tolerance), $"{tag}. Ожидалось {expected}, получено {actual}.")
        compared <- compared + 1

    for case in [ 2; 3; 6; 7 ] do
        let support =
            J.array "reactions" byCase[case]
            |> Array.map (fun r -> J.int "node" r, J.asNum r["FZ"] * 1.<kN>)
            |> Map.ofArray

        equal [ 1; 5 ] (List.ofSeq support.Keys)
        let ra, rb, _, _ = reference case 0.<m> false
        check $"{case} RA" 6e-5<kN> support[1] ra
        check $"{case} RB" 6e-5<kN> support[5] rb

        for bar in [ 2; 3 ] do
            for section in 1..9 do
                let x = float (bar - 2) * 2.<m> + float (section - 1) * 0.25<m>
                // В общем узле для 10 кН соседние элементы дают разные пределы QZ.
                // Для 6 кН в сечении x = 1 м выводится левый предел.
                let _, _, my, qz = reference case x (bar = 3)
                let moment, shear = table[case, bar, section]
                check $"{case} / {bar} / {section} MY" 6e-5<kN m> moment my
                check $"{case} / {bar} / {section} QZ" 6e-5<kN> shear qz

    equal 152 compared

[<Fact>]
let ``Реакции, моменты и поперечные силы шарнирного ригеля совпадают с 152 аналитическими значениями`` () =
    verify fixture

    match Environment.GetEnvironmentVariable "LIRA24_HINGED_RESULTS" with
    | null
    | "" -> ()
    | folder -> verify folder

[<Fact>]
let ``В полном примере рамы сверены все 24 сечения, 1375 значений РСН и 910 значений РСУ`` () =
    let plan = Path.Combine(fixture, "plan.json") |> J.read |> Plans.validate
    let report = Check.verify plan fixture
    equal J.empty report["errors"]
    let counts = report["counts"]
    equal (24, 1375, 910) (J.int "sections" counts, J.int "comparisons" counts, J.int "rsu_comparisons" counts)
