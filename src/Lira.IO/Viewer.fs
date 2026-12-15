namespace Lira.IO

open System
open System.Text.RegularExpressions
open Lira

type internal ViewModel =
    {
        Label: int
        Nodes: Map<int, Json>
        Bars: Map<int, Json>
        Kinds: Map<int, int>
        Fixed: Map<int, Json>
        Counts: Map<int, int>
        Fields: (string * Json) list
    }

    member v.Plate = v.Label = 3

module internal Viewer =
    let entries key data =
        // Ранние снимки могли разворачивать таблицу из единственной строки.
        match J.fallback key J.empty data with
        | Null -> [||]
        | Arr [||] -> [||]
        | Arr items when
            (match items[0] with
             | Arr _
             | Obj _ -> true
             | _ -> false)
            ->
            items
        | row -> [| row |]

    let rows key data = entries key data |> Array.map J.asArray

    let present =
        function
        | Null
        | Str ""
        | Str "0"
        | Int 0
        | Num 0.
        | Bool false -> false
        | _ -> true

    let text =
        function
        | Null -> ""
        | Str s -> s
        | cell -> Cell.text (J.toCell cell)

    let id value = Csv.id ((text value).Trim())

    let real value =
        let v = number ((text value).Trim().Replace(',', '.'))
        require (abs v <= 1e100) "Недопустимая величина для отчёта."
        v

    let keyed f (map: Map<int, 'a>) = Obj [ for KeyValue(k, x) in map -> string k, f x ]

    let private unitLabels source warn =
        let codes =
            J.props source
            |> List.map (fun (k, v) -> k.ToLowerInvariant(), text v)
            |> Map.ofList

        let find key domain =
            codes.TryFind key
            |> Option.bind (fun s ->
                match Int32.TryParse(s) with
                | true, n -> Map.tryFind n domain
                | _ -> None)

        let lengths =
            Map.ofList
                [
                    0, ("м", 1.<m>)
                    1, ("см", 0.01<m>)
                    2, ("мм", 0.001<m>)
                    3, ("фт", 0.3048<m>)
                    4, ("дюйм", 0.0254<m>)
                ]

        let g, d = find "geometry" lengths, find "displacements" lengths

        let force =
            find "force" (Map.ofList [ 0, "гс"; 1, "кгс"; 2, "тс"; 3, "Н"; 4, "кН"; 5, "МН"; 6, "lbf"; 7, "kip" ])

        let length = find "forcelength" lengths

        if g.IsNone || d.IsNone || force.IsNone || length.IsNone then
            warn "В model.json неполные коды единиц. Неизвестные единицы не пересчитывались."

        let label f =
            Option.map2 (fun symbol (l, _) -> f symbol l) force length
            |> Option.defaultValue "ед. CSV"
            |> Str

        let ratio = Option.map2 (fun (_, a) (_, b) -> b / a) g d |> J.optional Num

        Obj
            [
                "g", Str(g |> Option.map fst |> Option.defaultValue "ед. модели")
                "d", Str(d |> Option.map fst |> Option.defaultValue "ед. CSV")
                "ratio", ratio
                "f", Str(force |> Option.defaultValue "ед. CSV")
                "m", label (fun f l -> f + "·" + l)
                "pq", label (fun f l -> f + "/" + l)
                "pm", label (fun f l -> f + "·" + l + "/" + l)
            ]

    let private details plate (bars: Map<int, Json>) model warn =
        let mutable releases, counts, angles = Map.empty, Map.empty, Map.empty

        if not plate then
            try
                for r in rows "table15" model do
                    let i = id r[0]
                    require (bars.ContainsKey i && r.Length = 15) "Шарниры."

                    let ends =
                        [
                            for j in 0..1 do
                                let cell = r[5 + 7 * j]

                                if text cell <> "" && real cell = 0. then
                                    yield j + 1
                        ]

                    if not ends.IsEmpty then
                        releases <- releases.Add(i, J.ints ends)

                for r in rows "table22" model do
                    require (r.Length = 2) "Сечения."
                    counts <- counts.Add(id r[0], id r[1])

                for r in rows "table17" model do
                    require (r.Length = 2) "Углы."
                    angles <- angles.Add(id r[0], Num(real r[1]))
            with
            | Rejected _
            | :? IndexOutOfRangeException -> warn "Часть сведений о шарнирах, сечениях и ориентации недоступна."

        releases, counts, angles

    let geometry model warn =
        let label = id (J.get "systemLabel" model)
        require (List.contains label [ 2; 3; 5 ]) "Поддерживаются признаки схемы 2, 3 и 5."
        let plate = label = 3
        let mutable coords = Map.empty

        for r in rows "nodes" model do
            require (r.Length = 4) "Неверная ширина строки узлов."
            let i = id r[0]
            require (not (coords.ContainsKey i)) $"Повтор номера узла {i}."
            coords <- coords.Add(i, Vector.make (real r[1]) (real r[2]) (real r[3]))

        let nodes = coords |> Map.map (fun n p -> Arr [| Int n; Num p.X; Num p.Y; Num p.Z |])
        let mutable bars, kinds = Map.empty, Map.empty

        for r in rows "elements" model do
            require (r.Length = 3) "Неверная ширина строки элементов."
            let i, kind = id r[0], id r[1]

            let ids =
                match r[2] with
                | Str pair -> Regex.Split(pair.Trim(), @"\s*[,;]\s*|\s+") |> Array.map Csv.id
                | cell -> J.asArray cell |> Array.map id

            require (ids.Length = (if plate then 4 else 2)) $"Неподдерживаемое число узлов у элемента {i}."

            require
                (not (bars.ContainsKey i)
                 && Array.forall nodes.ContainsKey ids
                 && Array.distinct ids = ids)
                $"Проверьте номер и узлы элемента {i}."

            if plate then
                let pts = ids |> Array.map (fun n -> coords[n])
                let distinct f = pts |> Array.map f |> Array.distinct |> Array.length

                require
                    (kind = 11
                     && distinct (fun p -> p) = 4
                     && distinct _.X = 2
                     && distinct _.Y = 2
                     && distinct _.Z = 1)
                    $"Для схемы 3 нужен прямоугольный КЭ 11 в плоскости XY, проверьте № {i}."

            bars <- bars.Add(i, J.ints (Array.append [| i; kind |] ids))
            kinds <- kinds.Add(i, kind)

        require (not nodes.IsEmpty && not bars.IsEmpty) "Пустая геометрия."

        require
            (not plate || (coords.Values |> Seq.map _.Z |> Set.ofSeq).Count = 1)
            "Поддержана плита на одной отметке Z."

        let fixedNodes =
            [
                for r in rows "restraints" model do
                    let i = id r[0]

                    let flags =
                        [
                            for j in 1 .. min (r.Length - 1) Components.displacements.Length do
                                if present r[j] then
                                    yield Components.displacements[j - 1]
                        ]

                    if nodes.ContainsKey i && not flags.IsEmpty then
                        yield i, J.strings flags
            ]
            |> Map.ofList

        let assigned =
            [
                for r in rows "assignments" model do
                    if present r[1] then
                        yield string (id r[0]), Int(id r[1])
            ]
            |> Obj

        let sections =
            [
                for r in rows "stiffnesses" model do
                    if r.Length >= 5 then
                        yield string (id r[0]), Str(text r[4])
            ]
            |> Obj

        let units = unitLabels (J.fallback "units" (Obj []) model) warn
        let releases, counts, angles = details plate bars model warn

        let fields =
            [
                "label", Int label
                "releases", keyed (fun x -> x) releases
                "counts", keyed Int counts
                "angles", keyed (fun x -> x) angles
                "fixed", keyed (fun x -> x) fixedNodes
                "assigned", assigned
                "sections", sections
                "units", units
                "nodes", J.list (fun x -> x) nodes.Values
                "bars", J.list (fun x -> x) bars.Values
                "R", J.strings Statics.components
                "U", J.strings Components.displacements
                "F", J.strings (if plate then Components.plates else Components.bars)
            ]

        {
            Label = label
            Nodes = nodes
            Bars = bars
            Kinds = kinds
            Fixed = fixedNodes
            Counts = counts
            Fields = fields
        }

    let loads back (view: ViewModel) hasGroup warn =
        let dist (v: float) = v.ToString("G", inv)
        let mutable missing = 0

        let convert i item =
            let t, g, d = id (J.get "target" item), id (J.get "case" item), id (J.get "direction" item)
            let code = intText (text item["code"])

            require
                (d <= 6
                 && hasGroup g
                 && (if code = 0 then view.Nodes else view.Bars).ContainsKey t)
                "Цель нагрузки."

            let values = J.array "values" item |> Array.map real
            let local = code > 0 && code < 10
            let axis = Statics.components[d - 1] + (if local then "₁" else "")
            let moment = d > 3

            let obj =
                if code = 0 then "Узел"
                elif view.Plate then "Пластина"
                else "Стержень"

            let symbol = if moment then "кН·м" else "кН"
            let point = if moment then "Момент" else "Сила"
            let scale = float Units.gravity

            let kind, offset, ends, unit =
                match code, values with
                | 0, [| _; 0. |] -> point, "В узле", Null, symbol
                | (5 | 15), [| _; x; y; 0. |] when view.Plate || y = 0. ->
                    let at =
                        if view.Plate then
                            $"x = {dist x} м, y = {dist y} м"
                        else
                            $"От начала {dist x} м"

                    point, at, Null, symbol
                | (6 | 16), [| _; 0.; 0.; 0. |] ->
                    if view.Plate then
                        (if moment then point else "Давление"), "По площади", Null, symbol + "/м²"
                    else
                        (if moment then point else "Равномерная"), "По длине", Null, symbol + "/м"
                | (7 | 17), [| _; x; r; y |] when not view.Plate ->
                    "Трапеция", $"От начала {dist x} → {dist y} м", Num(r * scale), symbol + "/м"
                | _ -> reject "Тип нагрузки."

            Arr
                [|
                    Int(i + 1)
                    Int g
                    Str obj
                    Int t
                    Int code
                    Str kind
                    Str(if local then "Местная" else "Общая")
                    Str axis
                    Num(values[0] * scale)
                    ends
                    Str unit
                    Str(offset.Replace('.', ','))
                |]

        if not (J.has "loads" back) then
            J.empty
        elif
            J.fallback "units" Null back <> Str "tf"
            || J.fallback "length" Null back <> Str "m"
        then
            warn "В readback.json ожидались тс и м. Таблица нагрузок не построена."
            J.empty
        else
            let result =
                entries "loads" back
                |> Array.mapi (fun idx item ->
                    try
                        Some(convert idx item)
                    with
                    | Rejected _
                    | :? IndexOutOfRangeException ->
                        missing <- missing + 1
                        None)
                |> Array.choose (fun v -> v)

            if missing > 0 then
                warn $"Неполные или неподдержанные записи нагрузок не показаны — {missing}. См. readback.json."

            Arr result
