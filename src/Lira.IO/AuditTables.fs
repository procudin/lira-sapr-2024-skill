namespace Lira.IO

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open Lira

/// Ошибки структуры прерывают чтение. Диагностика модели собирается по кодам.
/// Для крупных схем сохраняем не более ста примеров каждого уровня и полные счётчики.
type internal AuditTables(label: int, data: Json) =
    let mutable errorCount, warningCount = 0, 0
    let errors, warnings = ResizeArray<Json>(), ResizeArray<Json>()

    let issue (items: ResizeArray<Json>) code message =
        if items.Count < 100 then
            items.Add(Obj [ "code", Str code; "message", Str message ])

    let validId =
        function
        | Int n when n > 0 -> true
        | _ -> false

    let plate = label = 3

    member _.Error code message =
        errorCount <- errorCount + 1
        issue errors code message

    member _.Warn code message =
        warningCount <- warningCount + 1
        issue warnings code message

    member x.Rows key width limit =
        let items = J.fallback key Null data

        let rows =
            match items with
            | Arr rows when rows.Length <= limit -> rows
            | _ -> reject $"Ожидается таблица {key}, не более {limit} строк."

        let seen = HashSet<int>()

        [|
            for idx, v in Array.indexed rows do
                match v with
                | Arr row when row.Length = width && validId row[0] ->
                    let n = J.asInt row[0]

                    if seen.Add n then
                        yield n, row
                    else
                        x.Error "duplicate_id" $"В таблице {key} повторяется номер {n}."
                | _ -> reject $"Неверная ширина или номер строки {idx + 1} таблицы {key}."
        |]

    member x.Nodes() =
        let near = Dictionary<int64 * int64 * int64, NodeId>()
        let rounded = Dictionary<float<m> * float<m>, NodeId>()
        let mutable nodes = Map.empty<NodeId, Position>
        let eps = Mesh.epsilon
        let bin v = int64 (floor (v / eps))

        let offsets =
            [|
                for i in -1L .. 1L do
                    for j in -1L .. 1L do
                        for k in -1L .. 1L -> i, j, k
            |]

        for n, r in x.Rows "nodes" 4 Mesh.maxNodes do
            let coord i = J.numIn $"Координата узла {n}" -1e9 1e9 r[i] * 1.<m>
            let p = Vector.make (coord 1) (coord 2) (coord 3)
            let duplicate (NodeId other) = x.Error "coincident_nodes" $"Совпадают узлы {other} и {n}."

            if plate then
                if abs p.Z > eps then
                    x.Error "out_of_plane" $"Узел {n} вне плоскости XY."

                let pt = Vector.make (Mesh.round 7 p.X) (Mesh.round 7 p.Y) 0.<m>
                let key = pt.X, pt.Y

                match rounded.TryGetValue key with
                | true, other -> duplicate other
                | _ -> ()

                rounded[key] <- NodeId n
                nodes <- nodes.Add(NodeId n, pt)
            else
                if label = 2 && abs p.Y > eps then
                    x.Error "out_of_plane" $"Плоская рама, но узел {n} вне XZ."

                let a, b, c = bin p.X, bin p.Y, bin p.Z

                offsets
                |> Array.tryPick (fun (i, j, k) ->
                    match near.TryGetValue((a + i, b + j, c + k)) with
                    | true, other when Vector.distance nodes[other] p <= eps -> Some other
                    | _ -> None)
                |> Option.iter duplicate

                near[(a, b, c)] <- NodeId n
                nodes <- nodes.Add(NodeId n, p)

        if nodes.IsEmpty then
            x.Error "no_nodes" "Модель без узлов."

        nodes

    member x.Elements(nodes: Map<NodeId, Position>) =
        let items = x.Rows "elements" 3 Mesh.maxElements
        let kind, length = if plate then 11, 4 else 10, 2
        let pattern = Regex(@"\A\s*[1-9]\d{0,9}(\s*,\s*[1-9]\d{0,9}){" + string (length - 1) + @"}\s*\z")
        let seen = Dictionary<NodeId list, int>()

        let valid =
            [|
                for i, row in items do
                    if row[1] <> Int kind then
                        x.Error "unsupported_type" $"КЭ {i} не относится к типу {kind}."
                    else
                        match row[2] with
                        | Str text when pattern.IsMatch text ->
                            let ids =
                                text.Split(',')
                                |> Array.map (fun v ->
                                    match Int32.TryParse v with
                                    | true, n -> NodeId n
                                    | _ -> NodeId 0)

                            let key = ids |> Array.sort |> Array.toList

                            if not (Array.forall nodes.ContainsKey ids) || (plate && Array.distinct ids <> ids) then
                                x.Error
                                    (if plate then "invalid_nodes" else "unknown_node")
                                    $"КЭ {i} ссылается на отсутствующий или повторяющийся узел."
                            elif not (seen.TryAdd(key, i)) then
                                x.Error "duplicate_element" $"Набор узлов КЭ {i} совпадает с КЭ {seen[key]}."
                            else
                                yield ElementId i, ids
                        | _ ->
                            x.Error
                                (if plate then "invalid_nodes" else "invalid_endpoints")
                                $"КЭ {i} требует {length} номеров узлов через запятую."
            |]

        if items.Length = 0 then
            x.Error "no_elements" "Модель без элементов."

        items |> Array.map (fst >> ElementId) |> Set.ofArray, valid

    member x.Assignments(elements: Set<ElementId>) =
        let plates = HashSet<SectionId>()

        let catalog =
            [
                for i, row in x.Rows "stiffnesses" 9 1000 do
                    if
                        not (Meshing.validSection row)
                        || (plate && not ((J.asString row[4]).Contains("PLATE_END")))
                    then
                        x.Error "invalid_section" $"Некорректная строка жёсткости {i}."
                    elif Tables.isPlateSection (Array.map J.toCell row) then
                        plates.Add(SectionId i) |> ignore

                    yield SectionId i
            ]
            |> Set.ofList

        if catalog.IsEmpty then
            x.Error "no_sections" "Каталог жёсткостей пуст."

        let used, assigned = HashSet<SectionId>(), HashSet<ElementId>()

        for n, row in x.Rows "assignments" 2 Mesh.maxElements do
            let known = elements.Contains(ElementId n)

            if not known then
                x.Error "unknown_element" $"Назначение для отсутствующего КЭ {n}."

            if known || not plate then
                match row[1] with
                | Int i when catalog.Contains(SectionId i) ->
                    if not plate && plates.Contains(SectionId i) then
                        x.Error
                            "invalid_section"
                            $"Некорректная строка жёсткости {i}. Плитная жёсткость назначена стержню {n}."

                    assigned.Add(ElementId n) |> ignore
                    used.Add(SectionId i) |> ignore
                | _ -> x.Error "unknown_section" $"У КЭ {n} отсутствует допустимая жёсткость."

        for ElementId n in elements - Set.ofSeq assigned do
            x.Error "missing_assignment" $"У КЭ {n} нет назначения."

        if not plate then
            for SectionId n in catalog - Set.ofSeq used do
                x.Warn "unused_section" $"Жёсткость {n} не используется."

    member x.Restraints(nodes: Map<NodeId, Position>) =
        let active = Dof.active label |> Set.ofArray

        [
            for n, r in x.Rows "restraints" 8 Mesh.maxNodes do
                if not (nodes.ContainsKey(NodeId n)) then
                    x.Error "unknown_support" $"Закреплён отсутствующий узел {n}."
                else
                    let axes =
                        [
                            for i, axis in Array.indexed Dof.all do
                                match r[i + 1] with
                                | Null
                                | Str "" -> ()
                                | Int 1
                                | Str "1" when active.Contains axis -> yield axis
                                | Int 1
                                | Str "1" when not plate -> x.Error "inactive_dof" $"Узел {n}, неактивная связь {axis}."
                                | _ -> x.Error "invalid_restraint" $"Узел {n}, недопустимая связь {axis}."
                        ]
                        |> Set.ofList

                    if not axes.IsEmpty then
                        yield NodeId n, axes
        ]
        |> Map.ofList

    member _.Result nodes elements supports components isolated extra =
        let fields =
            [
                "status", Str(if errorCount = 0 then "ok" else "error")
                "systemLabel", Int label
                "nodeCount", Int nodes
                "elementCount", Int elements
                "supportCount", Int supports
                "componentCount", Int components
                "isolatedCount", Int isolated
                "errorCount", Int errorCount
                "warningCount", Int warningCount
                "errors", Arr(errors.ToArray())
                "warnings", Arr(warnings.ToArray())
                "note",
                Str "Проверка топологии не доказывает устойчивость, прочность или корректность расчётной модели."
            ]

        Obj(fields @ extra)
