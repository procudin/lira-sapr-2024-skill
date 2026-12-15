namespace Lira

type ForceMismatch = { Element: ElementId; Section: CutId; Component: string; Comparison: Comparison }

type RecheckOutcome =
    | Inconsistent of count: int * first: ForceMismatch
    | Recalculated of balances: Map<BalanceLocation, Equilibrium> * issues: BalanceIssue array * accepted: bool

type CombinationRecheck = { Original: BalanceIssue array; Comparisons: int; Outcome: RecheckOutcome }

/// Альтернативный расчёт возможен только для линейной РСН с проверенными загружениями.
module CombinationBalance =
    let private rebuild
        (cases: Map<ElementId, LocalCut array> array)
        (factors: float array)
        (combined: Map<ElementId, LocalCut array>)
        =
        let active = factors |> Array.indexed |> Array.filter (fun (_, k) -> k <> 0.)
        let mutable comparisons = 0
        let mutable mismatches = 0
        let mutable first = None

        let memberCuts id (cuts: LocalCut array) =
            let sources = active |> Array.map (fun (i, k) -> struct (k, cases[i][id]))

            cuts
            |> Array.mapi (fun j cut ->
                // Общая с check оценка разрядности CSV для каждой компоненты.
                // Сверяем в местных осях до поворота, в том числе в промежуточных сечениях.
                let projection name (select: LocalCut -> float<'u>) =
                    let struct (expected, check) =
                        Superposition.compareBy (CsvTable 58) false sources (fun row -> select row[j]) (select cut)

                    comparisons <- comparisons + 1

                    if check.Delta > check.Limit then
                        mismatches <- mismatches + 1

                        if first.IsNone then
                            first <-
                                Some { Element = id; Section = CutId(j + 1); Component = name; Comparison = check }

                    expected

                {
                    Axial = projection "N" _.Axial
                    ShearY = projection "QY" _.ShearY
                    ShearZ = projection "QZ" _.ShearZ
                    Moment =
                        Vector.make
                            (projection "MX" _.Moment.X)
                            (projection "MY" _.Moment.Y)
                            (projection "MZ" _.Moment.Z)
                })

        let reconstructed = Map.map memberCuts combined

        let outcome =
            match first with
            | Some mismatch -> Error(mismatches, mismatch)
            | None -> Ok reconstructed

        comparisons, outcome

    /// Исходные невязки сохраняются. Ни состав нагрузок, ни пороги равновесия не меняются.
    let analyze geometry cases factors combined applied verified =
        let original = Balance.analyze geometry combined applied Balance.comboRelative

        let failed =
            original.Issues
            |> Array.choose (function
                | Imbalance(key, _, eq) -> Some(key, eq)
                | HingeMoment _ -> None)

        if not verified || failed.Length = 0 || failed.Length <> original.Issues.Length then
            original, None
        else
            let count, rebuilt = rebuild cases factors combined

            let finish result outcome =
                result, Some { Original = original.Issues; Comparisons = count; Outcome = outcome }

            match rebuilt with
            | Error(count, bad) -> finish original (Inconsistent(count, bad))
            | Ok forces ->
                let requested = dict failed
                let mutable checks = Map.empty

                let observe key eq =
                    if requested.ContainsKey key then
                        checks <- checks.Add(key, eq)

                let repeat = Balance.analyzeWith observe geometry forces applied Balance.comboRelative
                // Пересчитанные силы могут изменить относительную часть допуска.
                // Требуем пройти весь повторный баланс и каждый исходный порог в спорных местах.
                let accepted =
                    repeat.Issues.Length = 0
                    && failed
                       |> Array.forall (fun (key, eq) -> not (Balance.exceeds checks[key].Residual eq.Tolerance))

                let result = if accepted then repeat else original
                finish result (Recalculated(checks, repeat.Issues, accepted))
