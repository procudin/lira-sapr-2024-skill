namespace Lira.IO

open System
open System.IO
open System.Collections.Generic
open System.Text.RegularExpressions
open Lira
open Lira.IO.Files

module Export =
    let private limit path =
        require
            (File.Exists path && FileInfo(path).Length <= 128L * 1024L * 1024L)
            $"Нужен файл до 128 МиБ. Проверьте {path}."

    let private pairing (model: Json) (raw: Json) modelHash inputHash =
        J.fields
            [ "names"; "loads"; "units"; "length"; "rsuRows"; "rsn" ]
            [
                "textFile"
                "sha256"
                "sourceSha256"
                "modelSha256"
                "systemLabel"
                "loadValues"
                "title"
                "version"
            ]
            raw

        require (raw["units"] = Str "tf" && raw["length"] = Str "m") "Ожидаются исходные единицы tf и m."

        for k in [ "title"; "systemLabel"; "version"; "loadValues" ] do
            if J.has k model && J.has k raw then
                require (model[k] = raw[k]) $"Входные файлы расходятся по полю {k}."

        for data in [ model; raw ] do
            if J.has "version" data then
                require ((J.str "version" data).Split('.')[0] = "2024") "Требуется выгрузка ЛИРА-САПР 2024."

            Snapshot.designValues data

        let knownMode = [ model; raw ] |> List.exists (fun d -> J.has "mode" d || J.has "loadValues" d)
        let linked = Snapshot.hashes model raw (fun () -> modelHash) (fun () -> inputHash)

        if J.has "rsn" model then
            require (J.equal model["rsn"] raw["rsn"]) "Матрица РСН в model.json и readback.json различается."

        linked, knownMode

    let private geometry model =
        let system = J.fallback "systemLabel" (J.fallback "system" Null model) model |> J.asInt
        require (List.contains system [ 2; 3; 5 ]) "Поддерживаются только статические схемы 2, 3 и 5."
        require (J.fallback "system" (Int system) model = Int system) "Признаки схемы system и systemLabel различаются."
        let units = J.fallback "units" (Obj []) model
        require (J.fallback "geometry" (Int 0) units = Int 0) "Координаты схемы должны быть в метрах."
        let kind = if system = 3 then 11 else 10

        for n in [ "nodes"; "elements" ] do
            require (J.count n model > 0) $"Нет строк таблицы {n}."

        for row in J.array "nodes" model do
            let a = J.asArray row
            require (a.Length = 4) "Структура строки nodes неверна."
            J.id "узла" a[0] |> ignore
            a[1..] |> Array.iter (J.num "Координаты" >> ignore)

        for row in J.array "elements" model do
            let a = J.asArray row
            require (a.Length = 3 && a[1] = Int kind) $"Для схемы {system} нужен КЭ {kind}."
            J.id "элемента" a[0] |> ignore
            J.asString a[2] |> ignore

        Model.topology system 1.0<m> model

    let private settings model raw =
        let cases = J.toRows (J.get "cases" model)
        let byId = Tables.index "cases" cases
        let count = cases.Length
        let names = J.get "names" raw
        let rows = J.array "rsuRows" raw

        require
            (count > 0
             && (J.keys names).Length = count
             && [ 1..count ]
                |> List.forall (fun n -> byId.ContainsKey n && J.has (string n) names))
            "Различаются номера или количество загружений."

        require (rows.Length = 0 || rows.Length = count) "Неполная таблица РСУ."
        let titles, rsu = ResizeArray<string>(), ResizeArray<Json>()

        for i in 1..count do
            let r = cases[byId[i]]
            require (r.Length = 5) "Структура строки cases неверна."
            let title, task, category, extra = Cell.text r[1], Cell.text r[2], Cell.text r[3], Cell.text r[4]
            require (same title (J.str (string i) names)) $"Различаются имена загружения {i}."
            require (extra = "") $"Дополнительные параметры загружения {i} не поддержаны."

            require
                (task = ""
                 || task = "1. Основная задача: C1. Основная задача; D1. Основная задача")
                $"У загружения {i} неподдерживаемая привязка к задаче."

            titles.Add title

            if rows.Length = 0 then
                require (category = "") $"В таблице 25 задан вид загружения {i}, но документа 8 с РСУ нет."
            else
                let a = rows[i - 1] |> J.asArray |> Array.map (J.num "РСУ")
                require (a.Length = 14) $"Ожидаются 14 полей РСУ в строке {i}."

                require
                    ([ 1; 4; 5; 6 ] |> List.forall (fun j -> a[j] = 0.))
                    $"Дополнительные параметры РСУ {i} нельзя перенести без потерь."

                let compact text = Regex.Replace(text, @"\s+", "")

                let kind =
                    Duration.all
                    |> List.tryFind (fun k ->
                        compact (Duration.label k) = compact category && float (Duration.code k) = a[0])
                    |> expect $"Не совпадают код и вид РСУ {i} ({category})."

                require
                    ((a[2] = 0. || a[2] = 1.) && a[3] = floor a[3] && a[3] >= 0. && a[3] <= 9.)
                    $"Неподдерживаемый знак или группа РСУ {i}."

                rsu.Add(
                    Obj
                        [
                            "case", Int i
                            "kind", Str(string kind)
                            "sign", Int(int a[2])
                            "group", Int(int a[3])
                            "gamma", Num a[7]
                            "long", Num a[8]
                            "factors", J.nums a[9..]
                        ]
                )

        titles.ToArray(), rsu.ToArray()

    let decodeRow count (r: Json) =
        J.fields [ "target"; "code"; "direction"; "case"; "values" ] [] r
        let code = J.intIn "Код" 0 Int32.MaxValue r["code"]
        let vals = J.array "values" r |> Array.map (J.num "Нагрузка")
        require (vals.Length = (if code = 0 then 2 else 4)) "Неизвестный формат величин нагрузки."

        {
            Target = J.id "Цель" r["target"]
            Code = code
            Direction = J.intIn "Направление" 1 6 r["direction"]
            Case = CaseId(J.intIn "Загружение" 1 count r["case"])
            Values = vals
        }

    let private loadJson system units row =
        let convert (value: float) =
            if units = "tf" then
                Num value
            else
                let d = Decimal.Parse(value.ToString("R", inv), Globalization.NumberStyles.Float, inv)
                Num(float (d * 1M<tf> * Units.gravityExact / 1M<kN>))

        let kind =
            match system, row.Code with
            | _, 0 -> "node"
            | 3, 15 -> "platePoint"
            | 3, 16 -> "pressure"
            | (2 | 5), (5 | 15) -> "point"
            | (2 | 5), (6 | 16) -> "uniform"
            | (2 | 5), (7 | 17) -> "trapezoid"
            | _ -> reject $"Неподдерживаемый код нагрузки {row.Code} для схемы {system}."

        let a = row.Values

        Obj
            [
                "kind", Str kind
                "axis", Str(Direction.ofCode row.Direction |> Direction.name)
                "value", convert a[0]
                if List.contains row.Code [ 5; 6; 7 ] then
                    "system", Str "local"
                match kind with
                | "trapezoid" ->
                    "at", Num a[1]
                    "end", Num a[3]
                    "endValue", convert a[2]
                | "platePoint" ->
                    require (a[3] = 0.) "Дополнительная привязка сосредоточенной нагрузки плиты."
                    "x", Num a[1]
                    "y", Num a[2]
                | "point" ->
                    require (a[2..] = [| 0.; 0. |]) "Дополнительные параметры силы на стержне."
                    "at", Num a[1]
                | _ -> require (Array.forall ((=) 0.) a[1..]) $"Неподдерживаемые параметры нагрузки {kind}."
            ]

    let private group system units (titles: string array) (rows: LoadRow array) =
        let groups = Array.init titles.Length (fun _ -> ResizeArray<Json * ResizeArray<int>>())
        let seen = Dictionary<LoadRow, int>()
        let targets = Dictionary<LoadRow * int, ResizeArray<int>>()

        for row in rows do
            let (CaseId i) = row.Case

            let ordinal =
                match seen.TryGetValue row with
                | true, n -> n
                | _ -> 0

            seen[row] <- ordinal + 1
            // Повтор цели должен остаться отдельным воздействием.
            let key = { row with Target = 0 }, ordinal

            if not (targets.ContainsKey key) then
                let ids = ResizeArray<int>()
                groups[i - 1].Add(loadJson system units row, ids)
                targets.Add(key, ids)

            targets[key].Add row.Target

        titles
        |> Array.mapi (fun i title ->
            let entries = groups[i] |> J.list (fun (item, ids) -> J.set "targets" (J.ints ids) item)
            Obj [ "id", Int(i + 1); "name", Str title; "loads", entries ])

    let verifyRows (before: LoadRow array) (after: LoadRow array) =
        require (before.Length = after.Length) "После повторного разбора изменилось количество воздействий."
        let sameValue a b = close 0. 3e-15 a b && a = number (Native.fmt b)

        for i, (a, b) in Array.zip (Array.sort before) (Array.sort after) |> Array.indexed do
            require
                (a.Target = b.Target
                 && a.Code = b.Code
                 && a.Direction = b.Direction
                 && a.Case = b.Case
                 && a.Values.Length = b.Values.Length
                 && Array.forall2 sameValue a.Values b.Values)
                $"Не воспроизведены значения исходной нагрузки в тс, строка {i + 1}."

    let private verifyNative path (geom: Topology) (raw: Json) sources =
        limit path
        let input = Native.read path

        for NativeDoc n in input.Blocks.Keys do
            require ((n >= 0 && n <= 8) || n = 17 || n = -13) $"При импорте возможна потеря документа {n}."

        let header =
            Native.headerFields (input.Text 0)
            |> List.filter (fun (n, _) -> List.contains n [ 2; 8; 33; 39 ])

        let fields = Map.ofList header
        require (fields.Count = header.Length) "Повтор поля документа 0."
        require (fields.TryFind 2 = Some(string geom.System)) "Разные признаки схемы у текста и model.json."

        require
            (defaultArg (fields.TryFind 8) "0" = (if input.RsuRows.Length = 0 then "0" else "1"))
            "Неподдерживаемый признак РСУ."

        let labels =
            (defaultArg (fields.TryFind 39) "")
                .Split(';', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

        require
            (labels.Length = input.Names.Count
             && input.Names.Count = (J.keys raw["names"]).Length)
            "Ошибка в загружениях документа 0."

        for KeyValue(CaseId id, name) in input.Names do
            require (same name (J.str (string id) raw["names"])) "В тексте другой состав загружений."

        require (J.equal (J.list J.nums input.RsuRows) raw["rsuRows"]) "В тексте другие строки РСУ."
        let ids n k = input.Rows n |> Seq.map (fun row -> intText row[k]) |> Set.ofSeq
        require (ids 6 3 = ids 7 0) "Неиспользуемые величины нагрузок в документе 7."
        verifyRows sources input.Loads
        let points = input.Rows 4
        require (points.Length = geom.Nodes.Count) "Количество узлов в тексте отличается."

        for i, row in Array.indexed points do
            let v = geom.Nodes.TryFind(NodeId(i + 1)) |> expect $"Нет узла {i + 1}."
            // Текст геометрии содержит пять знаков после запятой в метрах.
            require
                (row.Length = 3
                 && Array.forall2 (close 5.1e-6<m> 1e-12) (Vector.values v) (Array.map (fun x -> number x * 1.<m>) row))
                $"Отличаются координаты узла {i + 1}."

        let members = input.Rows 1
        require (members.Length = geom.Elements.Count) "Другое число элементов."

        for i, row in Array.indexed members do
            let item = intText row[0], row[2..] |> Array.map (intText >> NodeId)
            require (geom.Elements.TryFind(ElementId(i + 1)) = Some item) "Другая топология в тексте."

    let checkDestination (dest: string) units =
        require (units = "tf" || units = "kN") "Допустимы единицы tf или kN."

        require
            (dest.EndsWith(".json", StringComparison.OrdinalIgnoreCase)
             && not (Path.Exists dest))
            "Нужен новый выходной файл .json."

    let plan folder dest units =
        checkDestination dest units

        let manifest =
            if File.Exists(folder </> "manifest.json") then
                require
                    (not (same (full dest) (full (folder </> "plan.json"))))
                    "Не добавляйте plan.json в состав исходной выгрузки. Укажите другое имя экспортируемого плана."

                Some(Snapshot.capture folder)
            else
                None

        let load name =
            let path = folder </> name
            limit path
            let digest = hash path
            let data = J.read path
            verifyHash path digest $"Файл {name} изменился."
            data, digest

        let model, modelHash = load "model.json"
        let raw, inputHash = load "readback.json"
        let linked, knownMode = pairing model raw modelHash inputHash
        let geom = geometry model
        let titles, settings = settings model raw
        let sources = J.array "loads" raw |> Array.map (decodeRow titles.Length)
        require (sources.Length > 0) "Не найдены исходные статические нагрузки."
        let cases = group geom.System units titles sources

        let data =
            Obj
                [
                    "mode", Str "replace"
                    "units", Str units
                    "cases", Arr cases
                    if settings.Length > 0 then
                        "rsu", Arr settings
                    if J.count "rsn" raw > 0 then
                        "rsn", raw["rsn"]
                ]

        let files =
            [
                for file in [ "input.txt"; "source.txt" ] do
                    let path = folder </> file

                    if File.Exists path then
                        verifyNative path geom raw sources
                        file
            ]

        let text = J.encode data
        let parsed = J.parse text |> Plans.validate
        Plans.checkGeometry geom parsed
        verifyRows sources (Load.rows parsed)

        require
            (J.equal (J.list (fun (r: Rsu) -> J.nums r.Row) parsed.Rsu) raw["rsuRows"]
             && J.equal (Plans.combinations parsed.Rsn) raw["rsn"])
            "После сборки изменились параметры РСУ или РСН."

        let warnings =
            [
                "Собственный вес, если он присутствует, выгружен как фиксированные числовые нагрузки. При изменении геометрии, сечений или плотности пересчитайте их отдельно. Не добавляйте вес повторно."
                if files.IsEmpty then
                    "Нет source.txt или input.txt для проверки исходных документов схемы."
                if not linked then
                    "Нет общей контрольной суммы пары файлов. Используйте данные из одной выгрузки."
                if not knownMode then
                    "В архивной выгрузке отсутствует loadValues. Проверьте, что загружения расчётные."
            ]

        Option.iter (Snapshot.unchanged folder) manifest
        ensureDir (parent dest)
        J.save dest data
        require (File.ReadAllText(dest) = text) "Изменилось содержимое файла после записи."

        Obj
            [
                "status", Str "ok"
                "file", Str dest
                "verified", Bool true
                "mode", Str "replace"
                "units", Str units
                "systemLabel", Int geom.System
                "caseCount", Int cases.Length
                "loadCount", Int sources.Length
                "groupedLoadCount", Int(cases |> Array.sumBy (J.count "loads"))
                "rsuCount", Int settings.Length
                "rsnCount", Int parsed.Rsn.Length
                "fixedLoads", Bool true
                "hashLinked", Bool linked
                "checkedText", J.strings files
                "warnings", J.strings warnings
            ]
