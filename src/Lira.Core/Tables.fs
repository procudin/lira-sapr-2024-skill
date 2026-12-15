namespace Lira

open System
open System.Text.RegularExpressions

type ModelSpec =
    {
        SystemLabel: int option
        Description: string
        LoadValues: int
        SelfWeight: float option
        Tables: Map<InputTable, Rows>
    }

module Tables =
    let order = [ 2; 3; 9; 10; 4; 17; 15; 22 ] |> List.map InputTable

    let field (InputTable n) =
        match n with
        | 2 -> "nodes"
        | 3 -> "elements"
        | 4 -> "restraints"
        | 9 -> "stiffnesses"
        | 10 -> "assignments"
        | 15 -> "hinges"
        | 17 -> "angles"
        | 22 -> "designSections"
        | 24 -> "rsn"
        | 25 -> "cases"
        | _ -> $"table{n}"

    let key (InputTable n as table) =
        if n = 15 || n = 17 || n = 22 then
            $"table{n}"
        else
            field table

    let core = [ 2; 3; 4; 9; 10 ]
    let bars = [ 14; 15; 17; 22; 28 ]
    let stable (InputTable n) = List.contains n core || List.contains n bars || n = 24 || n = 25
    let isFrame system = system = 2 || system = 5

    let standard system =
        [
            yield! core
            yield 25
            if isFrame system then
                yield! bars
        ]

    let result system =
        [
            yield! standard system
            if not (isFrame system) then
                yield 22
            if isFrame system || system = 3 then
                yield 24
        ]

    let nodeIds cell =
        let s = Cell.text cell

        require
            (Regex.IsMatch(s, @"^\s*[1-9][0-9]*(\s*,\s*[1-9][0-9]*)*\s*$"))
            "Проверьте перечень узлов через запятую."

        s.Split(',') |> Array.map (intText >> NodeId)

    let index name (rows: Rows) =
        let data = Collections.Generic.Dictionary<int, int>()

        for i in 0 .. rows.Length - 1 do
            let row = rows[i]
            require (row.Length > 0) $"Пустая строка в {name}."
            let id = positiveId name (Cell.text row[0])
            require (data.TryAdd(id, i)) $"Повтор номера {id} в {name}."

        data

    let topology system (units: float<m>) (nodes: Rows) (elements: Rows) =
        index "nodes" nodes |> ignore
        index "elements" elements |> ignore

        let points =
            nodes
            |> Array.map (fun row ->
                require (row.Length = 4) "Неверная ширина строки nodes."
                let coord c = number (Cell.text c) * units
                NodeId(Cell.int row[0]), Vector.make (coord row[1]) (coord row[2]) (coord row[3]))
            |> Map.ofArray

        let members =
            elements
            |> Array.map (fun row ->
                require (row.Length = 3) "Неверная ширина строки elements."
                let kind = positiveId "КЭ" (Cell.text row[1])
                let ids = nodeIds row[2]

                for NodeId n as id in ids do
                    require (Map.containsKey id points) $"Отсутствует узел {n}."

                if kind = 10 then
                    require (ids.Length = 2 && ids[0] <> ids[1]) "Для КЭ 10 укажите два разных узла."

                if kind = 11 then
                    require
                        (ids.Length = 4 && (Array.distinct ids).Length = 4)
                        "Для КЭ 11 требуются четыре разных узла."

                ElementId(Cell.int row[0]), (kind, ids))
            |> Map.ofArray

        { System = system; Nodes = points; Elements = members }

    let checkPlane (geometry: Topology) =
        match geometry.System with
        | 2
        | 3 as system ->
            let plane, offset =
                if system = 2 then
                    "XZ", fun p -> p.Y
                else
                    "XY", fun p -> p.Z

            for KeyValue(NodeId n, point) in geometry.Nodes do
                require (abs (offset point) <= Mesh.epsilon) $"Узел {n} вне плоскости {plane}."
        | _ -> ()

    let checkElements (geometry: Topology) =
        for KeyValue(ElementId id, (kind, nodes)) in geometry.Elements do
            match kind with
            | 10 ->
                require (geometry.Nodes[nodes[0]] <> geometry.Nodes[nodes[1]]) $"Стержень {id} получил нулевую длину."
            | 11 ->
                let p = Array.map (fun node -> geometry.Nodes[node]) nodes
                require ((Array.distinct p).Length = 4) $"Совпадают координаты узлов пластины {id}."
                let area i j k = Vector.cross (Vector.sub p[j] p[i]) (Vector.sub p[k] p[i]) |> Vector.norm
                require (area 0 1 2 > 0.<m^2> && area 3 2 1 > 0.<m^2>) $"Нулевая площадь части пластины {id}."
            | _ -> ()

    let validateGeometry (geometry: Topology) (tables: Map<InputTable, Rows>) =
        checkElements geometry

        for n in [ 15; 17; 22 ] do
            let key = InputTable n

            match tables.TryFind key with
            | None -> ()
            | Some rows ->
                require (isFrame geometry.System) $"Поле {field key} предназначено для рам с признаком 2 или 5."
                require (n <> 17 || geometry.System = 5) "Для поворота осей стержня нужен признак 5."

                for row in rows do
                    let id = Cell.int row[0]

                    require
                        (geometry.Elements.TryFind(ElementId id) |> Option.exists (fun (t, _) -> t = 10))
                        $"В {field key} отсутствует КЭ 10 с номером {id}."

                    if n = 15 && geometry.System = 2 then
                        for c in [ 2; 4; 6; 9; 11; 13 ] do
                            require (row[c] = Cell.Empty) $"Недопустимый шарнир КЭ {id} для схемы XZ."

        checkPlane geometry

        for row in tables.TryFind(InputTable 4) |> Option.defaultValue [||] do
            for j in 1 .. row.Length - 1 do
                if Cell.text row[j] = "1" then
                    Dof.check geometry.System (NodeId(Cell.int row[0])) j

    let isPlateSection (row: Cell array) =
        row.Length >= 5
        && (Cell.text row[1] = "36" || (Cell.text row[4]).Contains("PLATE_END"))

    let checkAssignments (geometry: Topology) (catalog: Rows) (assignments: Rows) =
        let available = index "stiffnesses" catalog

        for row in assignments do
            let n, section = Cell.int row[0], Cell.int row[1]
            require (available.ContainsKey section) $"Нет жёсткости {section}."
            let kind, _ = geometry.Elements.TryFind(ElementId n) |> expect $"Отсутствует КЭ {n}."
            let sectionRow = catalog[available[section]]

            if kind = 10 then
                require (not (isPlateSection sectionRow)) $"Плитная жёсткость {section} назначена стержню {n}."

            if kind = 11 && sectionRow.Length >= 5 then
                let text = Cell.text sectionRow[4]

                require
                    (not (
                        text.Contains("BAR_END")
                        || text.Contains(".profiles.srt", StringComparison.OrdinalIgnoreCase)
                    ))
                    $"Стержневая жёсткость {section} назначена пластине {n}."

    let merge table (original: Rows) (patch: Rows) =
        let name = field table
        let positions = index name original
        index name patch |> ignore
        let result = Array.copy original

        for row in patch do
            let n = Cell.int row[0]
            require (positions.ContainsKey n) $"В {name} отсутствует строка {n}. Запись отменена."
            result[positions[n]] <- row

        result

    /// Все ссылки и все строки патча проверяются до первого Apply.
    let prepareEdit system (source: Map<InputTable, Rows>) (patch: ModelSpec) =
        let mergeRows key rows = merge key source[key] rows

        let effective n =
            let key = InputTable n

            match patch.Tables.TryFind key with
            | Some rows -> mergeRows key rows
            | None -> source[key]

        let geometry = topology system 1.0<m> (effective 2) (effective 3)
        validateGeometry geometry patch.Tables

        if
            patch.Tables.ContainsKey(InputTable 10)
            || patch.Tables.ContainsKey(InputTable 3)
        then
            let assigned = effective 10 |> Array.filter (fun row -> Cell.text row[1] <> "")

            if assigned.Length > 0 then
                checkAssignments geometry (effective 9) assigned

        patch.Tables
        |> Map.map (fun (InputTable n as key) rows ->
            match n with
            | 2
            | 3 -> effective n
            | _ -> mergeRows key rows)

    let assertRows (InputTable n as table) (expected: Rows) (actual: Rows) =
        let name = field table
        require (expected.Length = actual.Length) $"Не совпало число строк в {name}."

        for r in 0 .. expected.Length - 1 do
            let a, b = expected[r], actual[r]

            if a.Length <> b.Length then
                reject $"Не совпало число столбцов в {name}."

            for c in 0 .. a.Length - 1 do
                let x, y = a[c], b[c]

                let ok =
                    if (n = 2 || n = 17) && c > 0 && not (Cell.blank x || Cell.blank y) then
                        close 1e-8 0. (Cell.real x) (Cell.real y)
                    elif n = 3 && c = 2 then
                        nodeIds x = nodeIds y
                    else
                        match x, y with
                        | Cell.Integer i, Cell.Integer j -> i = j
                        | _ -> (Cell.text x).Trim() = (Cell.text y).Trim()

                if not ok then
                    reject
                        $"Несовпадение {name}, строка {r + 1}, столбец {c + 1}. Ожидалось «{Cell.text x}», получено «{Cell.text y}»."

/// Таблица 24 профиля СП 20. Первые восемь столбцов содержат параметры загружений.
module Dcl =
    let private width (rows: Rows) =
        require
            (rows.Length > 0
             && rows[0].Length >= 8
             && Array.forall (fun (r: Cell array) -> r.Length = rows[0].Length) rows)
            "Проверьте формат таблицы РСН."

    let fill (plan: Plan) rows =
        width rows
        require (rows.Length = plan.Cases.Length + 1) "Число загружений в ЛИРЕ отличается от плана."

        Array.mapi
            (fun i (row: Cell array) ->
                let head = row[..7]

                if i > 0 && plan.Rsu.Length > 0 then
                    let rsu = plan.Rsu[i - 1]
                    head[2] <- Cell.Text(Duration.label rsu.Kind)
                    head[4] <- Cell.Text(if rsu.Sign then "+/-" else "+")
                    head[5] <- Cell.Integer rsu.Group
                    head[6] <- Cell.Real rsu.Gamma
                    head[7] <- Cell.Real rsu.LongTerm

                let extra =
                    plan.Rsn
                    |> Array.map (fun c ->
                        if i = 0 then
                            Cell.Text(c.Name + ";;1;")
                        else
                            Cell.Real c.Factors[i - 1])

                Array.append head extra)
            rows

    let read (rows: Rows) =
        width rows

        [|
            for c in 8 .. rows[0].Length - 1 do
                let label = Cell.text (rows[0][c])

                if label <> "" then
                    yield
                        {
                            Name = label.Split(';')[0]
                            Factors = [| for i in 1 .. rows.Length - 1 -> Cell.real (rows[i][c]) |]
                        }
        |]

    let verify (plan: Plan) rows =
        let columns = read rows
        require (columns.Length = plan.Rsn.Length) "Изменилось количество сочетаний РСН."

        if plan.Rsn.Length > 0 then
            require (rows.Length = plan.Cases.Length + 1) "Не совпало число загружений РСН."

            for i in 0 .. plan.Rsu.Length - 1 do
                let r, s = rows[i + 1], plan.Rsu[i]

                require
                    (Cell.text r[2] = Duration.label s.Kind
                     && Cell.text r[4] = (if s.Sign then "+/-" else "+")
                     && Cell.int r[5] = s.Group
                     && close 1e-6 0. s.Gamma (Cell.real r[6])
                     && close 1e-6 0. s.LongTerm (Cell.real r[7]))
                    $"Не подтверждены параметры РСН загружения {i + 1}."

        for i in 0 .. columns.Length - 1 do
            let a, b = plan.Rsn[i], columns[i]

            require
                (a.Name = b.Name
                 && a.Factors.Length = b.Factors.Length
                 && Array.forall2 (close 1e-7 0.) a.Factors b.Factors)
                $"Не совпадают коэффициенты или имя РСН {a.Name}."

        columns
