namespace Lira.IO

open System.IO
open Lira
open Lira.IO.Files

module Reactions =
    let private compact w =
        let rounded (v: float) = Num(number (v.ToString("G10", inv)))

        Array.map2 (fun key value -> key, rounded value) Statics.components (Statics.values w)
        |> Array.toList
        |> Obj

    let private hinge (h: ReleaseCheck) =
        let (ElementId e), (CutId s) = h.Hinge.Member, h.Section

        Obj
            [
                "element", Int e
                "end", Int(if h.Hinge.AtEnd then 2 else 1)
                "section", Int s
                "component", Str(Direction.name (Direction.Moment h.Hinge.Rotation))
                "moment", Num(float h.Value)
                "tolerance", Num(float h.Tolerance)
                "ok", Bool h.Passed
            ]

    let private location =
        function
        | BalanceLocation.Element(ElementId id) -> $"КЭ {id}"
        | BalanceLocation.Node(NodeId n) -> $"Свободные компоненты узла {n}"
        | BalanceLocation.Frame -> "Рама"

    let private issue =
        function
        | HingeMoment h -> hinge h |> J.set "where" (Str "Шарнир")
        | Imbalance(where, components, result) ->
            Obj
                [
                    "where", Str(location where)
                    "components", J.strings components
                    "residual", compact result.Residual
                    "tolerance", compact result.Tolerance
                ]

    let private recheck (details: CombinationRecheck) =
        let initial checks item =
            let entry = issue item

            match item with
            | Imbalance(key, _, _) ->
                match Map.tryFind key checks with
                | None -> entry
                | Some eq ->
                    entry
                    |> J.update
                        [ "recalculated_residual", compact eq.Residual; "recalculated_tolerance", compact eq.Tolerance ]
            | _ -> entry

        Obj
            [
                "comparisons", Int details.Comparisons
                match details.Outcome with
                | Inconsistent(count, bad) ->
                    let (ElementId id), (CutId section) = bad.Element, bad.Section
                    "accepted", Bool false
                    "mismatches", Int count

                    "first_mismatch",
                    Obj
                        [
                            "element", Int id
                            "section", Int section
                            "component", Str bad.Component
                            "actual", Num bad.Comparison.Actual
                            "expected", Num bad.Comparison.Expected
                            "delta", Num bad.Comparison.Delta
                            "limit", Num bad.Comparison.Limit
                        ]

                    "original_errors", J.list issue details.Original
                | Recalculated(checks, errors, accepted) ->
                    "accepted", Bool accepted
                    "mismatches", Int 0
                    "original_errors", J.list (initial checks) details.Original
                    "recalculated_errors", J.list issue errors
            ]

    let private recomputed =
        function
        | Some { Outcome = Recalculated(_, _, true) } -> true
        | _ -> false

    type private ReactionGroup =
        {
            Number: int
            Title: string
            Factors: float array option
            Balance: BalanceResult
            Retry: CombinationRecheck option
        }

    let private group item =
        let result = item.Balance
        let joint (NodeId n, w) = compact w |> J.set "node" (Int n)

        Obj
            [
                "id", Int item.Number
                "name", Str item.Title
                match item.Factors with
                | Some f ->
                    "factors", J.nums f

                    "source",
                    Str(
                        if recomputed item.Retry then
                            "superposition_6"
                        else
                            "table_58"
                    )

                    match item.Retry with
                    | Some details -> "recheck", recheck details
                    | None -> ()
                | None -> ()
                "status", Str(if result.Issues.Length = 0 then "ok" else "failed")
                "reactions", J.list joint result.Reactions
                "hinges", J.list hinge result.Hinges
                "external", compact result.External
                "support_sum", compact result.SupportSum
                "residual", compact result.Total.Residual
                "tolerance", compact result.Total.Tolerance
                "free_max_abs", compact result.FreeMaximum
                "member_max_abs", compact result.MemberMaximum
                "errors", J.list issue result.Issues
            ]

    let private limits =
        "Тест обмена для линейной рамы КЭ 10 с одноосным поворотом сечений, без жёстких вставок и полужёстких узлов. Проверяются загружения и РСН. РСУ не проверяются."

    let private verify folder note =
        let mutable supported = true

        let warn message =
            supported <- false
            note message

        let digest = Snapshot.capture folder
        let model, raw = J.read (folder </> "model.json"), J.read (folder </> "readback.json")

        let plan =
            if File.Exists(folder </> "plan.json") then
                J.read (folder </> "plan.json")
            else
                Obj []

        Snapshot.confirm folder model raw
        Snapshot.designValues model
        Snapshot.designValues raw
        let geometry, savedCounts = FrameInput.geometry model
        let system = J.int "systemLabel" model
        let names, rsn = FrameInput.cases model raw plan
        review (raw["units"] = Str "tf" && raw["length"] = Str "m") "Для readback.json требуются тс и м."
        let loads = J.array "loads" raw |> Array.map (Export.decodeRow names.Count)
        let inputChecked, title, sections = FrameInput.checkInput folder system names geometry loads warn

        if geometry.Releases |> Array.exists (fun h -> h.Rotation <> Axis.Y) then
            warn "На выгрузке ЛИРЫ проверены только шарниры MY."

        for KeyValue(ElementId n, bar) in geometry.Members do
            let x = bar.Basis.Ex

            if
                (x.X <> 0. && x.Y <> 0.)
                || (x.Y <> 0. && x.Z <> 0.)
                || (x.X <> 0. && x.Z <> 0. && bar.Angle <> 0.<deg>)
            then
                warn $"КЭ {n}. На выгрузках подтверждены ортогональные рамы и наклоны XZ без поворота."

        let inputs = Array.init names.Count (fun _ -> ResizeArray<Applied>())

        for row in loads do
            let (CaseId n) = row.Case
            Direction.ofCode row.Direction |> Direction.check system
            inputs[n - 1].AddRange(FrameLoads.resolve geometry row warn)

        let cases, counts = ReactionForces.read folder (CsvTable 6) (Array.ofSeq names.Values) geometry
        require (savedCounts.IsEmpty || counts = savedCounts) "Число сечений в CSV и таблице 22 не совпадает"

        match sections with
        | Some expected ->
            require (Array.ofSeq counts.Values = expected) "Число сечений в CSV и input.txt не совпадает."
        | None -> ()

        let combined =
            if rsn.Length > 0 then
                let rows, other = ReactionForces.read folder (CsvTable 58) (rsn |> Array.map _.Name) geometry
                require (counts = other) "Число сечений по загружениям и РСН различается."
                rows
            else
                require (Directory.GetFiles(folder, "*.58_1.full.csv").Length = 0) "Есть CSV РСН без коэффициентов."
                [||]

        let basic =
            cases
            |> Array.mapi (fun idx rows ->
                let result = Balance.analyze geometry rows (inputs[idx].ToArray()) Balance.caseRelative
                { Number = idx + 1; Title = names[idx + 1]; Factors = None; Balance = result; Retry = None })

        let combos =
            rsn
            |> Array.mapi (fun idx c ->
                let applied =
                    [|
                        for i, w in Array.indexed c.Factors do
                            if w <> 0. then
                                for item in inputs[i] -> { item with Action = Statics.scale w item.Action }
                    |]

                let verified =
                    inputChecked
                    && supported
                    && Array.forall2 (fun factor r -> factor = 0. || r.Balance.Issues.Length = 0) c.Factors basic

                let result, retry = CombinationBalance.analyze geometry cases c.Factors combined[idx] applied verified
                { Number = idx + 1; Title = c.Name; Factors = Some c.Factors; Balance = result; Retry = retry })

        let all = Array.append basic combos |> Array.map _.Balance
        let failed = (Array.filter (fun r -> r.Issues.Length > 0) all).Length
        let releases = all |> Array.collect _.Hinges

        let maxHinge =
            if releases.Length = 0 then
                Null
            else
                Num(releases |> Array.map (fun h -> abs (float h.Value)) |> Array.max)

        let maxResidual = all |> Array.map _.Total.Residual |> Array.fold Statics.maxAbs Statics.zero
        let countWhere f = geometry.Members.Values |> Seq.filter f |> Seq.length |> Int

        let totals =
            Obj
                [
                    "nodes", Int geometry.Points.Count
                    "elements", Int geometry.Members.Count
                    "sections", Int(Seq.sum counts.Values)
                    "supports", Int geometry.Supports.Count
                    "cases", Int names.Count
                    "rsn", Int rsn.Length
                    "rsn_recomputed", Int(combos |> Array.sumBy (fun r -> if recomputed r.Retry then 1 else 0))
                    "loads", Int loads.Length
                    "hinges", Int geometry.Releases.Length
                    "rotated", countWhere (fun bar -> bar.Angle <> 0.<deg>)
                    "inclined", countWhere (fun bar -> let z = abs bar.Basis.Ex.Z in z > 0. && z < 1.)
                    "hinge_checks", Int releases.Length
                    "hinge_mismatches", Int (Array.filter (fun (h: ReleaseCheck) -> not h.Passed) releases).Length
                    "failed_groups", Int failed
                ]

        let local = loads |> Array.filter (fun r -> r.Code >= 5 && r.Code <= 7)

        let details =
            if savedCounts.IsEmpty && sections.IsNone then
                limits + " Число сечений определено только по CSV."
            else
                limits

        failed,
        [
            "model", title
            "input_checked", Bool inputChecked
            "systemLabel", Int system
            "limits", Str details
            "cases", J.list group basic
            "rsn", J.list group combos
            "local_loads", Int local.Length
            "counts", totals
            "max_abs_hinge_moment", maxHinge
            "max_abs", compact maxResidual
        ]
        @ Snapshot.stamp folder digest model

    let run folder =
        let warnings, errors = ResizeArray<string>(), ResizeArray<string>()

        let status, fields =
            try
                let failed, details = verify folder warnings.Add

                (if failed > 0 then "failed"
                 elif warnings.Count > 0 then "review"
                 else "ok"),
                details
            with
            | NeedsReview text ->
                warnings.Add text
                "review", []
            | ex ->
                errors.Add(errorText ex)
                "failed", []

        let tolerance =
            Obj
                [
                    "absolute", compact Balance.absolute
                    "relative", Obj [ "cases", Num Balance.caseRelative; "rsn", Num Balance.comboRelative ]
                    "rule",
                    Str
                        "Абсолютная часть плюс коэффициент на сумму модулей слагаемых. Для рамы абсолютная часть умножается на число опор."
                ]

        Obj
            [
                "status", Str status
                "model", Null
                "input_checked", Bool false
                "cases", J.empty
                "rsn", J.empty
                "local_loads", Int 0
                "warnings", J.strings warnings
                "errors", J.strings errors
                "limits", Str limits
                "units",
                Obj
                    [
                        "force", Str "kN"
                        "moment", Str "kN*m"
                        "length", Str "m"
                        "kN_per_tf", Num(float Units.gravity)
                    ]
                "convention",
                Str
                    "Глобальные XYZ, реакции опор на раму. Пары по правой руке. Суммы моментов относительно (0,0,0). Положительная входная нагрузка направлена против заданной глобальной или местной оси."
                "tolerance_rule", tolerance
            ]
        |> J.update fields
