namespace Lira.IO

open System.Collections.Generic
open System.IO
open Lira
open Lira.IO.Files

module Check =
    type private Data = Dictionary<Station, Dictionary<int, float array>>

    let private point =
        function
        | Station.Node(NodeId n) -> J.ints [ 0; n ]
        | Station.Centre(ElementId e) -> J.ints [ 0; e; 1 ]
        | Station.Cut(ElementId e, CutId s) -> J.ints [ 0; e; s ]

    let private groups (data: Data) station =
        match data.TryGetValue station with
        | true, items -> items
        | _ -> Dictionary<int, float array>()

    let private read folder table family (titles: string array) =
        let data = Data()
        let count = titles.Length
        let caption = Csv.checkCaption table titles

        if count > 0 then
            Csv.each folder table family caption (fun row key values ->
                let group = Csv.group table row
                Csv.id row["ID"] |> ignore
                require (group <= count) $"В плане нет номера {group}."
                let items = groups data key

                if not (items.TryAdd(group, values)) then
                    reject $"Повтор строки для {key}, номер {group}."

                data[key] <- items)

        data

    let private selections folder family (plan: Plan) =
        let data = Dictionary<Station, ResizeArray<Selected>>()

        if plan.Rsu.Length > 0 then
            let rowIds = HashSet<int>()

            Csv.each folder (CsvTable 8) family ignore (fun row key values ->
                Csv.id row["КРТ"] |> ignore
                require (row["Г"] <> "") "Отсутствует группа РСУ."

                let record =
                    {
                        Row = Csv.id row["ID"]
                        Column = Csv.id row["СТ"]
                        Response = values
                        Cases = Csv.includedCases plan.Cases.Length row["ЗАГРУЖЕНИЯ"]
                    }

                require (rowIds.Add record.Row) $"Повтор ID строки РСУ {record.Row}."

                if not (data.ContainsKey key) then
                    data.Add(key, ResizeArray())

                data[key].Add record)
            // В полной таблице 8 этой версии ID сквозные для всех сечений.
            for id in 1 .. rowIds.Count do
                require (rowIds.Contains id) $"Пропуск ID строки РСУ {id}."

        data

    let private completeness family nodeCount (sections: int array) (stations: Set<Station>) =
        if family = Displacement then
            let want = [ 1..nodeCount ] |> Seq.map (NodeId >> Station.Node) |> Set.ofSeq

            if want <> stations then
                let show =
                    function
                    | Station.Node(NodeId n) -> $"(0, {n})"
                    | x -> string x

                let diff =
                    Set.union (want - stations) (stations - want)
                    |> Seq.truncate 8
                    |> Seq.map show
                    |> String.concat ", "

                reject $"Неполный набор узлов, разность множеств {diff}."
        else
            let expected = Array.sum sections

            let valid =
                function
                | Station.Cut(ElementId e, CutId s) -> e <= sections.Length && s <= sections[e - 1]
                | Station.Centre(ElementId e) -> e <= sections.Length
                | _ -> false

            require
                (stations.Count = expected && Set.forall valid stations)
                $"Неверный набор сечений. Ожидалось {expected}, получено {stations.Count}."

    type private Totals(fields: string array, active: bool) =
        let maxima = Array.zeroCreate<float> fields.Length
        let mutable comparisons = 0
        let mutable mismatches = 0
        member _.Comparisons = comparisons
        member _.Mismatches = mismatches

        member _.Maxima =
            Obj
                [
                    if active then
                        for i in 0 .. fields.Length - 1 -> fields[i], Num(number (maxima[i].ToString("G10", inv)))
                ]

        member _.Add i (item: Comparison) =
            maxima[i] <- max maxima[i] item.Delta
            comparisons <- comparisons + 1

            if item.Delta > item.Limit then
                mismatches <- mismatches + 1

    let verify (plan: Plan) folder =
        let digest = Snapshot.capture folder
        let input = Native.read (folder </> "input.txt")
        let topology = SolverInput.topology input
        let n = SolverInput.checkPlan input topology plan
        let factors = Factors.check folder plan
        let snapshot, back = folder </> "model.json", folder </> "readback.json"
        let model = if File.Exists snapshot then J.read snapshot else Obj []
        let raw = if File.Exists back then J.read back else Obj []
        Snapshot.confirm folder model raw
        SolverInput.checkReadback input plan raw

        let geometry =
            if File.Exists snapshot then
                Some(SolverInput.checkModel input topology model)
            else
                None

        let sections = SolverInput.checkSections input topology model plan
        let mm = (J.fallback "units" (Obj []) model |> J.fallback "displacements" Null) = Int 2
        let family = if topology.System = 3 then PlateForce else BarForce
        let cases, combos = plan.Cases.Length, plan.Rsn.Length
        let caseNames, comboNames = (plan.Cases |> Array.map _.Name), (plan.Rsn |> Array.map _.Name)

        let weights =
            plan.Rsn
            |> Array.map (fun combo ->
                combo.Factors
                |> Array.mapi (fun i k -> i + 1, k)
                |> Array.filter (snd >> ((<>) 0.)))

        let selected = selections folder family plan
        let rsu = Totals(Components.fields family, plan.Rsu.Length > 0)
        let errors, examples = ResizeArray<Json>(), ResizeArray<Json>()
        let mutable zeros = 0

        let check name kind rawId combinedId =
            let fields = Components.fields kind
            let totals = Totals(fields, combos > 0)
            let raw = read folder (CsvTable rawId) kind caseNames
            let actual = read folder (CsvTable combinedId) kind comboNames

            let stations =
                seq {
                    yield! raw.Keys
                    yield! actual.Keys

                    if kind <> Displacement then
                        yield! selected.Keys
                }
                |> Set.ofSeq

            completeness kind topology.Nodes.Count sections stations

            for key in stations do
                let src, dest = groups raw key, groups actual key

                let missingCases =
                    [
                        for i in 1..cases do
                            if not (src.ContainsKey i) then
                                yield i
                    ]

                let missingRsn =
                    [
                        for i in 1..combos do
                            if not (dest.ContainsKey i) then
                                yield i
                    ]

                if not (missingCases.IsEmpty && missingRsn.IsEmpty) then
                    errors.Add(
                        Obj
                            [
                                "point", point key
                                "missing_cases", J.ints missingCases
                                "missing_rsn", J.ints missingRsn
                            ]
                    )

                let compare (stats: Totals) table label index (values: float array) weights =
                    let terms = weights |> Array.map (fun (id, k) -> struct (k, src[id]))

                    for j in 0 .. fields.Length - 1 do
                        let value = Superposition.compareComponent (CsvTable table) mm terms j values[j]
                        stats.Add j value

                        if value.ZeroLimited || value.Delta > value.Limit then
                            let issue =
                                Obj
                                    [
                                        label, Int index
                                        "point", point key
                                        "component", Str fields[j]
                                        "expected", Num value.Expected
                                        "actual", Num value.Actual
                                        "delta", Num value.Delta
                                        "tolerance", Num value.Limit
                                    ]

                            if value.ZeroLimited then
                                zeros <- zeros + 1

                                if examples.Count < 10 then
                                    examples.Add issue
                            else
                                errors.Add issue

                if kind <> Displacement && plan.Rsu.Length > 0 then
                    if not (selected.ContainsKey key) then
                        errors.Add(Obj [ "missing_rsu", point key ])
                    elif missingCases.IsEmpty then
                        for row in selected[key] do
                            Superposition.weights plan.Rsu row
                            |> compare rsu 8 "rsu_row" row.Row row.Response

                if missingCases.IsEmpty then
                    for KeyValue(id, values) in dest do
                        compare totals combinedId "rsn" id values weights[id - 1]

            [
                name, Int stations.Count
                name + "_expected", Int(stations.Count * fields.Length * combos)
                name + "_compared", Int totals.Comparisons
            ],
            totals

        let nodeCounts, nodes = check "nodes" Displacement 5 23
        let sectionCounts, cuts = check "sections" family 6 58

        let counts =
            [
                "planned_loads_checked", Int n
                "total_loads", Int input.Loads.Length
                "cases", Int cases
                "rsn", Int combos
                "zero_limited", Int zeros
                "comparisons", Int(nodes.Comparisons + cuts.Comparisons)
                "mismatches", Int(nodes.Mismatches + cuts.Mismatches)
                "rsu_rows", Int(selected.Values |> Seq.sumBy _.Count)
                "rsu_sections", Int selected.Count
                "rsu_comparisons", Int rsu.Comparisons
                "rsu_mismatches", Int rsu.Mismatches
            ]

        Obj
            [
                "status", Str(if errors.Count = 0 then "ok" else "failed")
                "counts", Obj(counts @ factors @ nodeCounts @ sectionCounts)
                "max_abs", Obj [ "rsu", rsu.Maxima; "nodes", nodes.Maxima; "sections", cuts.Maxima ]
                "errors", Arr(errors.ToArray())
                if examples.Count > 0 then
                    "zero_limited_examples", Arr(examples.ToArray())
                match geometry with
                | Some g -> "geometry", g
                | None -> ()
            ]
        |> J.update (Snapshot.stamp folder digest model)

    let run plan folder =
        try
            verify plan folder
        with ex ->
            Obj
                [
                    "status", Str "failed"
                    "counts", Obj []
                    "max_abs", Obj []
                    "errors", J.strings [ errorText ex ]
                ]
