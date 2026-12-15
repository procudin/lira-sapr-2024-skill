namespace Lira.IO

open System
open System.IO
open Lira

module Meshing =
    let read path =
        require (FileInfo(path).Length <= 32L * 1024L * 1024L) "Входной JSON превышает 32 МиБ."
        let data = J.read path
        J.props data |> ignore
        data

    let validSection (row: Json array) =
        let cell =
            function
            | Str text -> text.IndexOfAny([| '\t'; '\r'; '\n'; '\000' |]) < 0
            | Int _
            | Long _
            | Null -> true
            | Num n -> Double.IsFinite n
            | _ -> false

        row.Length = 9
        && Array.forall cell row
        && (match row[0], row[4] with
            | Int i, Str s -> i > 0 && not (String.IsNullOrWhiteSpace s)
            | _ -> false)

    let private cmask label value =
        let active = Dof.active label

        let reason =
            if label = 3 then
                "Допустимы связи Z, UX и UY."
            else
                $"Некорректные связи {J.encode value} для признака {label}."

        match value with
        | Str "fixed" -> Set.ofArray active
        | Str "pinned" -> active |> Array.filter Dof.translation |> Set.ofArray
        | Arr axes ->
            let result =
                axes
                |> Array.map (fun v -> active |> Array.tryFind (fun d -> v = Str(string d)) |> expect reason)

            require (Array.distinct result = result) reason
            Set.ofArray result
        | _ -> reject reason

    let private overrides label data =
        let mutable items = Map.empty

        for item in J.asArray data do
            J.fields [ "i"; "j"; "dofs" ] [] item
            let key = J.id "i" item["i"], J.id "j" item["j"]
            require (not (items.ContainsKey key)) $"Неверная или повторная позиция опоры {key}."
            items <- items.Add(key, cmask label item["dofs"])

        items

    let private baseSupports nx ny label raw =
        let data =
            match raw with
            | Obj _ -> raw
            | _ -> Obj [ "default", raw ]

        J.fields [ "default" ] [ "overrides" ] data
        let fallback = cmask label data["default"]
        let custom = J.fallback "overrides" J.empty data |> overrides label
        require (custom |> Map.forall (fun (i, j) _ -> i <= nx && j <= ny)) "Неверная или повторная позиция опоры."

        [
            for j in 1..ny do
                for i in 1..nx -> (i, j), custom.TryFind(i, j) |> Option.defaultValue fallback
        ]
        |> Map.ofList

    let private vector count bound reason value =
        let values =
            match value with
            | Arr items -> items
            | _ -> Array.create count value

        require (values.Length = count) reason

        values
        |> Array.map (function
            | Int n when 1 <= n && n <= bound -> n
            | _ -> reject reason)

    let private num lo hi reason =
        function
        | (Int _ | Long _ | Num _) as value ->
            let x = J.asNum value
            require (lo <= x && x <= hi) reason
            x
        | _ -> reject reason

    let private coordinates start values name =
        let steps = J.asArray values
        require (steps.Length > 0 && steps.Length <= 500) $"{name} должен содержать от 1 до 500 шагов."

        steps
        |> Array.scan
            (fun acc value ->
                let v = num 1e-5 1e6 $"Недопустимый шаг в {name}." value
                Mesh.round 9 (acc + v * 1.<m>))
            start

    let private node (NodeId i) = Int i
    let private element (ElementId i) = Int i
    let private idNumber (NodeId i) = i
    let private section (SectionId n) = Int n
    let private joint (i, j, n) = Obj [ "i", Int i; "j", Int j; "node", node n ]

    let private line (coordinates: float<m> array) extra i (group: GridLine) =
        Obj(
            [ "index", Int(i + 1); "coordinate", Num(float coordinates[i]); "nodes", J.list node group.Nodes ]
            @ extra group
        )

    let private model label fallback (data: Json) (mesh: Mesh) =
        let desc = J.fallback "description" (Str fallback) data |> J.asString
        require (desc.Length <= 255 && not (desc.Contains('\000'))) "В description допустимо до 255 символов UTF-16."
        let mode = J.fallback "loadValues" (Int 0) data
        require (mode = Int 0 || mode = Int 1) "loadValues должен быть 0 или 1."

        let nodes =
            mesh.Points
            |> Array.mapi (fun idx p -> Arr [| Int(idx + 1); Num(float p.X); Num(float p.Y); Num(float p.Z) |])

        let elements =
            mesh.Elements
            |> Array.mapi (fun i e ->
                let links = e.Nodes |> Array.map (idNumber >> string) |> String.concat ", "
                Arr [| Int(i + 1); Int(if label = 3 then 11 else 10); Str links |])

        let assignments =
            mesh.Elements
            |> Array.mapi (fun i e -> Arr [| Int(i + 1); section e.Stiffness |])

        let restraints =
            [|
                for KeyValue(id, axes) in mesh.Supports ->
                    Arr
                        [|
                            yield node id
                            for d in Dof.all do
                                yield (if axes.Contains d then Int 1 else Null)
                        |]
            |]

        Obj
            [
                "systemLabel", Int label
                "description", Str desc
                "loadValues", mode
                "nodes", Arr nodes
                "elements", Arr elements
                "restraints", Arr restraints
                "stiffnesses", data["stiffnesses"]
                "assignments", Arr assignments
                if J.has "selfWeight" data then
                    num 1e-37 3e38 "selfWeight должен быть положительным числом." data["selfWeight"]
                    |> ignore

                    "selfWeight", data["selfWeight"]
            ]

    let frame data =
        let label = J.int "systemLabel" data
        require (Tables.isFrame label) "Поддерживаются только признаки 2 и 5."

        let required =
            [
                "systemLabel"
                "spansX"
                "heights"
                "sections"
                "stiffnesses"
                "supports"
                if label = 5 then
                    "spansY"
            ]

        J.fields required [ "description"; "origin"; "divisions"; "loadValues"; "selfWeight" ] data
        let start = J.fallback "origin" (J.ints [ 0; 0; 0 ]) data |> J.asArray
        require (start.Length = 3) "Проверьте начало координат origin."
        let origin i = num -1e7 1e7 "Проверьте начало координат origin." start[i] * 1.<m>
        require (label = 5 || origin 1 = 0.<m>) "Для плоской рамы Y должен быть нулевым."
        let xs = coordinates (origin 0) data["spansX"] "spansX"

        let ys =
            if label = 5 then
                coordinates (origin 1) data["spansY"] "spansY"
            else
                [| 0.<m> |]

        let levels = coordinates (origin 2) data["heights"] "heights"
        let catalog = J.array "stiffnesses" data |> Array.map J.asArray

        require
            (catalog.Length >= 1
             && catalog.Length <= 1000
             && catalog
                |> Array.indexed
                |> Array.forall (fun (i, r) -> validSection r && r[0] = Int(i + 1)))
            "stiffnesses требует от 1 до 1000 полных строк таблицы 9 с номерами от 1 по порядку."

        let kinds = Part.kinds label
        let names = List.map Part.name kinds
        let split = J.fallback "divisions" (Obj []) data
        J.fields names [] data["sections"]
        J.fields [] names split
        let vector count bound key = vector count bound $"{key} — целое 1…{bound} или {count} таких чисел."

        let parts =
            [
                for kind in kinds do
                    let name = Part.name kind

                    let coords =
                        match kind with
                        | Part.Column -> levels
                        | Part.BeamX -> xs
                        | Part.BeamY -> ys

                    let sections =
                        vector (levels.Length - 1) catalog.Length ("sections." + name) (J.get name data["sections"])
                        |> Array.map SectionId

                    let divisions = vector (coords.Length - 1) 200 ("divisions." + name) (J.fallback name (Int 1) split)
                    yield kind, { Sections = sections; Divisions = divisions }
            ]
            |> Map.ofList

        let supports = baseSupports xs.Length ys.Length label data["supports"]

        let mesh, grid =
            Mesh.frame { System = label; Xs = xs; Ys = ys; Levels = levels; Parts = parts; Supports = supports }

        let lists (g: GridLine) = [ for p in Part.all -> Part.name p, J.list element g.Parts[p] ]

        let floors =
            grid.Floors
            |> Array.mapi (fun i g ->
                Obj(
                    [
                        "level", Int i
                        "z", Num(float levels[i])
                        "nodes", J.list node g.Nodes
                        "joints", J.list joint g.Joints
                    ]
                    @ lists g
                ))

        let memberOf (p: MemberPath) =
            Obj
                [
                    "kind", Str(Part.name p.Part)
                    "i", Int p.I
                    "j", Int p.J
                    "level", Int p.Level
                    "section", section p.Section
                    "nodes", J.list node p.Path
                    "elements", J.list element p.Elements
                ]

        let groups =
            Obj
                [
                    "systemLabel", Int label
                    "axesX", Arr(Array.mapi (line xs lists) grid.AxesX)
                    "axesY", Arr(Array.mapi (line ys lists) grid.AxesY)
                    "levels", Arr floors
                    for p in Part.all do
                        Part.name p, J.list element (grid.Floors |> Seq.collect (fun f -> f.Parts[p]))
                    "members", J.list memberOf grid.Paths
                    "supports", J.list node mesh.Supports.Keys
                ]

        model label "Стержневая рама" data mesh, groups

    let private slabCoords title source =
        let msg = $"Проверьте координаты {title}. Требуется возрастание с шагом от 0,00001 м."

        let values =
            match source with
            | Obj _ ->
                J.fields [ "spans" ] [ "origin"; "divisions" ] source
                let spans = J.array "spans" source
                require (spans.Length >= 1 && spans.Length <= 500) $"Нужны пролёты {title}."
                let why = $"Проверьте начало оси и разбивку {title}."
                let origin = J.fallback "origin" (Int 0) source |> num -1e7 1e7 why
                let n = J.fallback "divisions" (Int 1) source |> vector spans.Length 500 why
                require (Array.sum n <= 1000) why
                let coords = ResizeArray<float<m>>()
                coords.Add(origin * 1.<m>)

                for i = 0 to spans.Length - 1 do
                    let width = num Double.Epsilon 2e7 $"Проверьте пролёты {title}." spans[i] * 1.<m>
                    let start = coords[coords.Count - 1]

                    for j in 1 .. n[i] do
                        coords.Add(Mesh.round 9 (start + width * float j / float n[i]))

                coords.ToArray()
            | Arr items -> items |> Array.map (fun v -> num -1e7 1e7 msg v * 1.<m>)
            | _ -> reject msg

        require
            (values.Length >= 2
             && values.Length <= 1001
             && Array.forall (fun v -> abs v <= 1e7<m>) values
             && Array.pairwise values |> Array.forall (fun (a, b) -> b - a >= Mesh.minSize))
            msg

        values

    let slab data =
        J.fields
            [ "systemLabel"; "x"; "y"; "stiffnesses"; "supports" ]
            [ "description"; "loadValues"; "selfWeight"; "openings" ]
            data

        require (data["systemLabel"] = Int 3) "Требуется признак схемы 3."
        let x, y = slabCoords "x" data["x"], slabCoords "y" data["y"]

        require
            (x.Length * y.Length <= Mesh.maxNodes
             && (x.Length - 1) * (y.Length - 1) <= Mesh.maxElements)
            $"До удаления отверстий допускается до {Mesh.maxNodes} узлов и {Mesh.maxElements} КЭ."

        let catalog = J.array "stiffnesses" data |> Array.map J.asArray

        require
            (catalog.Length = 1
             && validSection catalog[0]
             && catalog[0][0] = Int 1
             && (J.asString (catalog[0][4])).Contains("PLATE_END"))
            "Требуется одна полная строка жёсткости плиты с номером 1."

        let openings = J.fallback "openings" J.empty data
        let cuts = J.asArray openings
        require (cuts.Length <= 300) "Допустимо до 300 прямоугольных вырезов."

        let range n =
            function
            | Arr [| Int a; Int b |] when 1 <= a && a <= b && b < n -> [ a..b ]
            | pair -> reject $"Недопустимый диапазон ячеек {J.encode pair}."

        let mutable removed = Set.empty

        for cut in cuts do
            J.fields [ "i"; "j" ] [] cut
            let hor, ver = range x.Length cut["i"], range y.Length cut["j"]

            for j in ver do
                for i in hor do
                    require (not (removed.Contains(i, j))) "Вырезы перекрывают одну и ту же ячейку."
                    removed <- Set.add (i, j) removed

        let settings = data["supports"]
        J.fields [] [ "edges"; "nodes" ] settings
        let sides = J.fallback "edges" (Obj []) settings
        J.fields [] Mesh.sides sides
        let edges = J.props sides |> List.map (fun (side, v) -> side, cmask 3 v) |> Map.ofList
        let points = J.fallback "nodes" J.empty settings |> overrides 3
        let mesh, grid = Mesh.slab { Xs = x; Ys = y; Openings = removed; Edges = edges; Overrides = points }

        let cells =
            grid.Cells
            |> Array.mapi (fun idx (i, j) ->
                Obj [ "i", Int i; "j", Int j; "element", Int(idx + 1); "nodes", J.list node mesh.Elements[idx].Nodes ])

        let groups =
            Obj
                [
                    "systemLabel", Int 3
                    "axesX", Arr(Array.mapi (line x (fun _ -> [])) grid.AxesX)
                    "axesY", Arr(Array.mapi (line y (fun _ -> [])) grid.AxesY)
                    "joints", J.list joint grid.Joints
                    "cells", Arr cells
                    "plates", J.ints [ 1 .. cells.Length ]
                    "edges", Obj [ for key in Mesh.sides -> key, J.list node grid.Edges[key] ]
                    "boundary", J.list node grid.Boundary
                    "supports", J.list node mesh.Supports.Keys
                    "openings", openings
                ]

        model 3 "Плита КЭ 11" data mesh, groups
