namespace Lira

open System
open System.Collections.Generic

/// Перемещения в узле, усилия в сечении или в центре плиты.
/// Суперэлементы не поддерживаются и отклоняются при чтении.
[<RequireQualifiedAccess>]
type Station =
    | Node of NodeId
    | Cut of ElementId * CutId
    | Centre of ElementId

type ResultFamily =
    | Displacement
    | BarForce
    | PlateForce

module Components =
    let displacements = [| "X"; "Y"; "Z"; "UX"; "UY"; "UZ"; "W" |]
    let bars = [| "N"; "MX"; "MY"; "QZ"; "MZ"; "QY"; "RY"; "RZ"; "BW"; "TW" |]
    let plates = [| "NX"; "NY"; "NZ"; "TXY"; "TXZ"; "MX"; "MY"; "MXY"; "QX"; "QY"; "RZ" |]

    let fields =
        function
        | Displacement -> displacements
        | BarForce -> bars
        | PlateForce -> plates

type Selected = { Row: int; Cases: int array; Column: int; Response: float array }

[<Struct>]
type Comparison = { Expected: float; Actual: float; Delta: float; Limit: float; ZeroLimited: bool }

module Superposition =
    /// Проверяем выбранный решателем набор и столбец, не поиск экстремума.
    let weights (settings: Rsu array) (selected: Selected) =
        require
            (selected.Column >= 1 && selected.Column <= 5)
            $"Для строки РСУ {selected.Row} не задан столбец {selected.Column}."

        let groups = HashSet<int>()

        selected.Cases
        |> Array.map (fun signed ->
            let n = abs signed
            require (n >= 1 && n <= settings.Length) $"Нет параметров загружения {n}."
            let row = settings[n - 1]

            require
                (row.Group = 0 || groups.Add row.Group)
                $"В строке РСУ {selected.Row} нарушено взаимоисключение группы {row.Group}."

            require (signed > 0 || row.Sign) $"Для загружения {n} не задана перемена знака."
            n, float (sign signed) * row.Factors[selected.Column - 1])

    // Усечение при экспорте допускает полную единицу последнего разряда.
    // Ширина целой части учитывается по-разному в пяти таблицах ЛИРЫ.
    let step (CsvTable kind) (value: float) =
        let digits =
            if value = 0. then
                0
            else
                max 0 (int (floor (log10 (abs value))) + 1)

        let power =
            match kind with
            | 5 -> digits - 5
            | 6 -> max 0 (digits - 1) - 6
            | 8 -> digits - 5
            | 23
            | 58 -> digits - 6
            | _ -> reject $"Неизвестная точность таблицы {kind}."

        pown 10. power

    /// Складываются только одноимённые компоненты одной точки в единицах её CSV.
    let inline internal compareBy
        (CsvTable output as table)
        millimetres
        (terms: struct (float * 'row) array)
        (select: 'row -> float<'u>)
        actual
        =
        let raw = CsvTable(if output = 23 then 5 else 6)
        let expected = terms |> Accurate.sumBy (fun struct (k, row) -> k * select row)
        let delta = abs (expected - actual) |> float |> finite "разности усилий"

        let tolerance enlarged =
            let error =
                terms
                |> Accurate.sumBy (fun struct (w, row) ->
                    let v = float (select row)
                    abs w * (if enlarged && v = 0. then 1e-4 else step raw v))

            let last =
                if enlarged && actual = 0.0<_> then
                    2e-4
                else
                    step table (float actual)

            finite "допуске" (error + last + 1e-12)

        let limit = tolerance false
        // Пороги вывода нуля подтверждены только для перемещений в мм в 2024.2.3.0.
        let widened =
            if output = 23 && millimetres && delta > limit then
                tolerance true
            else
                limit

        let limited = delta > limit && delta <= widened

        struct (expected,
                {
                    Expected = float expected
                    Actual = float actual
                    Delta = delta
                    Limit = (if limited then widened else limit)
                    ZeroLimited = limited
                })

    let compareComponent table millimetres (terms: struct (float * float array) array) column actual =
        let struct (_, comparison) = compareBy table millimetres terms (fun row -> row[column]) actual
        comparison
