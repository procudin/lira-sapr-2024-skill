namespace Lira.IO

open System
open System.Text.RegularExpressions
open System.Collections.Generic
open Lira
open Lira.IO.Files

module SolverInput =
    let private field n header =
        match Native.headerFields header |> List.filter (fst >> ((=) n)) with
        | [] -> None
        | [ _, v ] -> Some v
        | _ -> reject $"Повтор поля {n} в параметрах схемы."

    let checkDocuments (input: NativeInput) =
        if input.Blocks.ContainsKey(NativeDoc 3) then
            let catalog = HashSet<int>()

            for row in input.Rows 3 do
                let id = Csv.integer 0 row[0]
                require (row.Length >= 2) "Пустая строка жёсткости в документе 3."

                if id = 0 then
                    require (catalog.Count > 0) "Строка продолжения без жёсткости в документе 3."
                else
                    require (catalog.Add id) $"Повтор жёсткости {id} в документе 3."

            input.Rows 1
            |> Array.iteri (fun i r ->
                require (r.Length >= 2) $"Нет назначения жёсткости КЭ {i + 1}."
                let id = Csv.id r[1]
                require (catalog.Contains id) $"Нет жёсткости {id} из назначения КЭ {i + 1} в документе 3.")

        let flag = field 8 (input.Text 0) |> Option.defaultValue "0"
        require (flag = (if input.RsuRows.Length = 0 then "0" else "1")) "Неподдерживаемый признак РСУ в документе 0."

    let topology (input: NativeInput) =
        checkDocuments input
        let label = field 2 (input.Text 0) |> expect "Нет признака схемы." |> Csv.id
        require (List.contains label [ 2; 3; 5 ]) "Нет поддерживаемого признака схемы в файле расчёта."

        let nodes =
            input.Rows 4
            |> Array.mapi (fun n row ->
                require (row.Length = 3) "Неполные координаты входной схемы."
                let coord i = number row[i] * 1.0<m>
                NodeId(n + 1), Vector.make (coord 0) (coord 1) (coord 2))
            |> Map.ofArray

        let kind, length = if label = 3 then 11, 4 else 10, 2

        let elements =
            input.Rows 1
            |> Array.mapi (fun i r ->
                let ids = r[2..] |> Array.map (Csv.id >> NodeId)

                require
                    (r.Length = length + 2
                     && Csv.id r[0] = kind
                     && (Array.distinct ids).Length = length
                     && Array.forall nodes.ContainsKey ids)
                    $"Недопустимый тип или узлы КЭ {i + 1} во входной схеме."

                ElementId(i + 1), (kind, ids))
            |> Map.ofArray

        require (not nodes.IsEmpty && not elements.IsEmpty) "Во входной схеме отсутствуют узлы или элементы."
        let geometry = { System = label; Nodes = nodes; Elements = elements }
        Tables.checkPlane geometry
        Tables.checkElements geometry
        geometry

    let sections header count =
        let assigned = HashSet<int>()
        let amounts = Array.create count 2
        let entries = field 4 header |> Option.defaultValue ""

        for entry in entries.Split(';', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries) do
            let parts = entry.Split(':', StringSplitOptions.TrimEntries)
            require (parts.Length = 2 && parts[1] <> "") "Проверьте назначение числа сечений."
            let n = Csv.integer 2 parts[0]

            for token in Regex.Split(Regex.Replace(parts[1], @"\s*-\s*", "-"), @"\s+") do
                let span = token.Split('-') |> Array.map Csv.id
                let first, last = span[0], Array.last span

                require
                    (span.Length <= 2 && first <= last && last <= count)
                    "Неизвестный диапазон КЭ в параметрах сечений."

                for e in first..last do
                    require (assigned.Add e) $"Повторное назначение числа сечений для КЭ {e}."
                    amounts[e - 1] <- n

        amounts

    let checkPlan (input: NativeInput) topology (plan: Plan) =
        Plans.checkGeometry topology plan
        // В extend в плане нет отдельных записей от собственного веса и прежних нагрузок.
        for row in input.Loads do
            Native.checkLoad topology row

        require (plan.Rsu.Length = input.RsuRows.Length) "Число строк РСУ в документе 8 отличается от плана."

        for i in 0 .. plan.Rsu.Length - 1 do
            let a, b = plan.Rsu[i].Row, input.RsuRows[i]

            require
                (a.Length = b.Length
                 && a[..6] = b[..6]
                 && Array.forall2 (close 1e-8 0.) a[7..] b[7..])
                $"Отличаются параметры РСУ в документе 8 для загружения {i + 1}."

        let ids = input.Loads |> Array.map _.Case |> Set.ofArray

        require
            (plan.Cases.Length = input.Names.Count
             && ids = Set.ofSeq input.Names.Keys
             && plan.Cases
                |> Array.forall (fun c -> input.Names.TryFind c.Id |> Option.exists (same c.Name)))
            "Входной файл решателя содержит другой набор загружений."

        let expected = Load.rows plan

        match LoadMatching.tryMissing expected input.Loads with
        | None -> ()
        | Some row ->
            let (CaseId n) = row.Case

            reject
                $"В файле расчёта не найдена нагрузка из плана, загружение {n}, объект {row.Target}, код {row.Code}, направление {row.Direction}."

        require
            (plan.Mode = Extend || expected.Length = input.Loads.Length)
            "В файле для расчёта остались лишние нагрузки."

        expected.Length

    let checkReadback (input: NativeInput) (plan: Plan) raw =
        Snapshot.designValues raw

        if J.has "names" raw then
            Snapshot.checkTitles (Snapshot.inputTitles input) (Snapshot.rawTitles raw)

        if J.has "loads" raw then
            require (raw["units"] = Str "tf" && raw["length"] = Str "m") "Для readback.json требуются тс и м."
            let loads = J.array "loads" raw |> Array.map (Export.decodeRow input.Names.Count)
            require (Array.sort input.Loads = Array.sort loads) "Нагрузки в readback.json и input.txt различаются."

        if J.has "rsuRows" raw then
            require
                (J.equal (J.list J.nums input.RsuRows) raw["rsuRows"])
                "Разные строки РСУ в readback.json и input.txt."

        if J.has "rsn" raw then
            Snapshot.combinations plan.Cases.Length [ Obj [ "rsn", Plans.combinations plan.Rsn ]; raw ]
            |> ignore

    let private table name model = J.fallback name J.empty model |> J.toRows

    let private optionalIndex name model =
        let rows = table name model
        Tables.index name rows |> ignore

        rows
        |> Array.map (fun row ->
            require (row.Length = 2) $"Неверное число полей в {name}."
            Cell.int row[0], Csv.id (Cell.text row[1]))
        |> Map.ofArray

    let checkModel (input: NativeInput) (geometry: Topology) model =
        require
            ([ "nodes"; "elements"; "systemLabel" ] |> List.forall (fun k -> J.has k model))
            "Неполный снимок model.json. Требуются systemLabel, nodes и elements."

        Snapshot.designValues model

        if J.has "cases" model then
            Snapshot.checkTitles (Snapshot.inputTitles input) (Snapshot.modelTitles model)

        require (geometry.System = J.int "systemLabel" model) "Разные признаки схемы в модели и файле расчёта."

        require
            ((J.fallback "units" (Obj []) model |> J.fallback "geometry" (Int 0)) = Int 0)
            "Сверка геометрии требует координат в метрах."

        let nodes = table "nodes" model
        require (nodes.Length = geometry.Nodes.Count) "Разное число узлов в снимке и входе решателя."

        for i = 1 to nodes.Length do
            let node = nodes[i - 1]
            let v = geometry.Nodes[NodeId i] |> Vector.values

            require
                (node.Length = 4
                 && Csv.id (Cell.text node[0]) = i
                 && Array.forall2 (fun p c -> close 5.1e-6<m> 0. p (Cell.real c * 1.0<m>)) v node[1..])
                $"Другие координаты узла {i} во входе решателя."

        let elements = table "elements" model
        require (elements.Length = geometry.Elements.Count) "Разное число КЭ в снимке и входе решателя."
        let assignments = optionalIndex "assignments" model
        let members = input.Rows 1

        require
            (not (J.has "assignments" model) || assignments.Count = members.Length)
            "Неполные назначения жёсткостей."

        for i = 1 to elements.Length do
            let el = elements[i - 1]
            let kind, links = geometry.Elements[ElementId i]

            require
                (el.Length = 3
                 && Csv.id (Cell.text el[0]) = i
                 && Cell.int el[1] = kind
                 && Tables.nodeIds el[2] = links
                 && (assignments.IsEmpty || assignments.TryFind i = Some(Csv.id (members[i - 1][1]))))
                $"Другая топология или номер жёсткости КЭ {i} во входе решателя."

        if J.has "restraints" model then
            let rows = table "restraints" model
            Tables.index "restraints" rows |> ignore

            let supports =
                [
                    for r in rows do
                        let id = NodeId(Cell.int r[0])

                        require
                            (geometry.Nodes.ContainsKey id && (r.Length = 7 || r.Length = 8))
                            "Проверьте строку связей узла."

                        for j in 1 .. r.Length - 1 do
                            match Cell.text r[j] with
                            | "0"
                            | "" -> ()
                            | "1" ->
                                Dof.check geometry.System id j
                                yield Cell.int r[0], j
                            | _ -> reject $"Недопустимый признак связи узла {Cell.int r[0]}."
                ]

            let locked =
                [
                    for r in input.Rows 5 do
                        for x in r[1..] -> Csv.id r[0], Csv.id x
                ]

            require (List.sort supports = List.sort locked) "Не совпадают связи узлов в снимке и входе решателя."

        Obj
            [
                "status", Str "ok"
                "nodes", Int nodes.Length
                "elements", Int elements.Length
                "assignments", Int assignments.Count
                "restraints", Bool(J.has "restraints" model)
            ]

    let checkSections (input: NativeInput) (geometry: Topology) model (plan: Plan) =
        let counts =
            if geometry.System = 3 then
                Array.create geometry.Elements.Count 1
            else
                sections (input.Text 0) geometry.Elements.Count

        if geometry.System <> 3 then
            let saved = optionalIndex "table22" model

            require
                (not (J.has "table22" model)
                 || saved = (counts |> Array.mapi (fun i n -> i + 1, n) |> Map.ofArray))
                "Число сечений в таблице 22 отличается от параметров решателя."

        if J.has "rsn" model then
            let rsn = J.array "rsn" model |> Array.map Plans.readCombination

            let matches (a: Combination) (b: Combination) =
                a.Name = b.Name
                && a.Factors.Length = b.Factors.Length
                && Array.forall2 (close 1e-7 1e-9) a.Factors b.Factors

            require
                (rsn.Length = plan.Rsn.Length && Array.forall2 matches rsn plan.Rsn)
                "Имена или коэффициенты РСН исходной модели отличаются от плана."

        counts
