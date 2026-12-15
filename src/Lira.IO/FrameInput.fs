namespace Lira.IO

open System
open System.IO
open Lira
open Lira.IO.Files

module FrameInput =
    let private rows key model =
        match J.fallback key J.empty model with
        | Null -> [||]
        | r -> J.toRows r

    let private indexed key model =
        let data = rows key model
        Tables.index key data |> ignore
        data |> Array.map (fun r -> Cell.int r[0], r[1..]) |> Map.ofArray

    let private dataTables elements model =
        let get key size =
            let data = indexed key model

            if not data.IsEmpty then
                require (Set.ofSeq data.Keys = elements) $"Неполная {key}."

                for KeyValue(_, row) in data do
                    review (row.Length = size) $"Неизвестный формат {key}."

            data

        for key, width, length, value in [ "table14", 7, 6, 0.; "table28", 1, 1, 1. ] do
            for KeyValue(n, row) in get key width do
                review
                    (row[.. length - 1] |> Array.forall (Cell.real >> ((=) value)))
                    $"{key} КЭ {n}. Допускаются только элементы без вставок и множителей."

        let releases =
            [|
                for KeyValue(n, row) in get "table15" 14 do
                    for i in 0 .. row.Length - 1 do
                        if Cell.text row[i] <> "" then
                            let axis = i % 7 + 1

                            review
                                (axis >= 4 && axis <= 6 && Cell.real row[i] = 0.)
                                $"КЭ {n}. Допускаются только нулевые вращательные шарниры."

                            yield
                                {
                                    Member = ElementId n
                                    AtEnd = i >= 7
                                    Rotation = [| Axis.X; Axis.Y; Axis.Z |][axis - 4]
                                }
            |]

        let angles = get "table17" 1 |> Map.map (fun _ row -> Cell.real row[0] * 1.<deg>)

        let sections =
            get "table22" 1
            |> Map.toSeq
            |> Seq.map (fun (n, row) ->
                let count = Csv.id (Cell.text row[0])
                require (count >= 2) $"Менее двух сечений КЭ {n}."
                ElementId n, count)
            |> Map.ofSeq

        releases, angles, sections

    let private supports system (points: Map<NodeId, Position>) model =
        let fixedNodes =
            [
                for KeyValue(n, fields) in indexed "restraints" model do
                    require
                        (points.ContainsKey(NodeId n) && (fields.Length = 6 || fields.Length = 7))
                        $"Проверьте связи узла {n}."

                    let flags =
                        fields
                        |> Array.map (
                            Cell.text
                            >> function
                                | "1" -> true
                                | ""
                                | "0" -> false
                                | _ -> raise (NeedsReview $"Нестандартные связи {n}.")
                        )

                    review (flags.Length < 7 || not flags[6]) $"Депланация в узле {n}."

                    flags
                    |> Array.iteri (fun i locked ->
                        if locked then
                            Dof.check system (NodeId n) (i + 1))

                    if Array.exists id flags then
                        yield
                            NodeId n,
                            { Translation = (flags[0], flags[1], flags[2]); Rotation = (flags[3], flags[4], flags[5]) }
            ]
            |> Map.ofList

        require (not fixedNodes.IsEmpty) "Не найдены опорные связи."
        fixedNodes

    let geometry model =
        let system = J.int "systemLabel" model
        review (Tables.isFrame system) "Поддерживаются только признаки 2 и 5."
        let units = J.fallback "units" (Obj []) model
        let code key = J.fallback key Null units

        review
            (code "geometry" = Int 0 && code "force" = Int 4 && code "forceLength" = Int 0)
            "Проверьте единицы. Требуются геометрия в м, усилия в кН и кН·м."

        for key in [ "barAxes"; "nodeAxes"; "angles"; "offsets"; "rotations"; "localAxes" ] do
            review
                (List.contains (J.fallback key Null model) [ Null; J.empty; Obj [] ])
                $"Требуется ручная проверка {key}."

        let nodes = rows "nodes" model

        let members =
            J.array "elements" model
            |> Array.map (fun item ->
                match J.asArray item with
                | [| n; kind; Arr pair |] ->
                    let link = pair |> Array.map (J.id "узла" >> string) |> String.concat ","
                    [| J.toCell n; J.toCell kind; Cell.Text link |]
                | r -> Array.map J.toCell r)

        require (nodes.Length > 0 && members.Length > 0) "Пустая схема."

        for row in members do
            require (row.Length = 3) "Проверьте формат стержней."
            review (Cell.int row[1] = 10) $"Элемент {Cell.int row[0]} не КЭ 10."

        let topology = Tables.topology system 1.<m> nodes members
        Tables.checkPlane topology
        let ids = topology.Elements.Keys |> Seq.map (fun (ElementId n) -> n) |> Set.ofSeq
        let releases, angles, sections = dataTables ids model

        let bars =
            topology.Elements
            |> Map.map (fun (ElementId n) (_, links) ->
                let angle = angles.TryFind n |> Option.defaultValue 0.<deg>
                Statics.memberOf topology.Nodes links[0] links[1] angle)

        {
            Points = topology.Nodes
            Members = bars
            Supports = supports system topology.Nodes model
            Releases = releases
        },
        sections

    let cases model raw plan =
        let names = Snapshot.rawTitles raw

        let titles =
            if J.has "cases" model then
                let actual = Snapshot.modelTitles model
                Snapshot.checkTitles names actual
                actual
            else
                names

        if J.has "cases" plan then
            let items = J.array "cases" plan
            require (Array.map (J.int "id") items = [| 1 .. names.Count |]) "Набор загружений plan.json отличается."

            for c in items do
                let n = J.int "id" c
                Snapshot.checkName "загружения" n names[n] (J.str "name" c)

        titles, Snapshot.combinations names.Count [ plan; raw; model ]

    let private anglesAndReleases (geometry: FrameGeometry) (input: NativeInput) =
        let mutable angles = Map.empty

        for row in input.Rows 17 do
            review (row.Length = 2) "Нестандартное задание местных осей в документе 17."
            let i = Csv.id row[0]
            let key = ElementId i

            require
                (geometry.Members.ContainsKey key && not (angles.ContainsKey key))
                $"Неверный номер стержня в документе 17, КЭ {i}."

            angles <- angles.Add(key, number row[1] * 1.<deg>)

        for KeyValue(ElementId n as e, bar) in geometry.Members do
            let actual = angles.TryFind e |> Option.defaultValue 0.<deg>
            require (close 1e-5<deg> 5e-6 actual bar.Angle) $"Угол КЭ {n} не совпадает с input.txt."

        let joints =
            input.Rows 2
            |> Array.map (fun r ->
                review (r.Length = 4 && number r[3] = 0.) "Поддерживаются только абсолютные шарниры."
                ElementId(Csv.id r[0]), Csv.id r[1], Csv.id r[2])

        let expected =
            geometry.Releases
            |> Array.map (fun h -> h.Member, (if h.AtEnd then 2 else 1), Direction.code (Direction.Moment h.Rotation))

        require (Array.sort joints = Array.sort expected) "Шарниры в model.json и input.txt различаются."

    let checkInput folder system names (geometry: FrameGeometry) (loads: LoadRow array) warn =
        let path = folder </> "input.txt"

        if not (File.Exists path) then
            warn "Нет input.txt для сверки исходной схемы и нагрузок на опоры."
            false, Null, None
        else
            let input =
                try
                    Native.parseForBalance (Csv.text path)
                with Rejected msg when msg.Contains("единицы текстовой схемы") ->
                    raise (NeedsReview "Неизвестные единицы input.txt.")

            review
                (input.Blocks.Keys
                 |> Seq.forall (fun (NativeDoc k) -> (0 <= k && k <= 8) || k = 17 || k = -13))
                "Дополнительные документы схемы требуют ручной проверки осей, вставок и связей."

            SolverInput.checkDocuments input
            let header = Native.headerFields (input.Text 0) |> Map.ofList
            require (header.TryFind 2 = Some(string system)) "Не совпадает признак схемы."

            if header.ContainsKey 39 then
                Snapshot.checkTitles names (Snapshot.inputTitles input)

            anglesAndReleases geometry input
            let members = input.Rows 1

            review
                (members |> Array.forall (fun r -> r.Length = 4 && r[0] = "10"))
                "В стержнях обнаружены дополнительные поля, углы или иной тип КЭ."

            require
                (Seq.toList geometry.Members.Keys = List.map ElementId [ 1 .. members.Length ])
                "Разная нумерация стержней."

            for i = 1 to members.Length do
                let r, bar = members[i - 1], geometry.Members[ElementId i]

                require
                    (NodeId(Csv.id r[2]) = bar.Start && NodeId(Csv.id r[3]) = bar.Finish)
                    $"Расхождение узлов стержня {i}."

            let coords = input.Rows 4
            require (Seq.toList geometry.Points.Keys = List.map NodeId [ 1 .. coords.Length ]) "Разная нумерация узлов."

            for i = 1 to coords.Length do
                let row = coords[i - 1]
                let v j = number row[j] * 1.<m>

                require
                    (row.Length = 3
                     && Vector.distance geometry.Points[NodeId i] (Vector.make (v 0) (v 1) (v 2)) < 1e-5<m>)
                    $"Расхождение координат узла {i}."

            let constraints =
                input.Rows 5
                |> Array.map (fun r -> NodeId(Csv.id r[0]), Array.map Csv.id r[1..] |> Array.sort)

            review (constraints.Length = (Map.ofArray constraints).Count) "Несколько строк связей для одного узла."

            let flags (s: Support) =
                let a, b, c = s.Translation
                let d, e, f = s.Rotation

                [| a; b; c; d; e; f |]
                |> Array.indexed
                |> Array.choose (fun (i, locked) -> if locked then Some(i + 1) else None)

            require
                (Map.ofArray constraints = Map.map (fun _ -> flags) geometry.Supports)
                "Закрепления в model.json и input.txt различаются."
            // Нагрузка непосредственно в закреплении сокращается с реакцией. Сверяем её отдельно.
            require (Array.sort input.Loads = Array.sort loads) "Нагрузки в readback.json и input.txt различаются."
            let sections = SolverInput.sections (input.Text 0) members.Length
            true, J.optional Str (header.TryFind 1), Some sections
