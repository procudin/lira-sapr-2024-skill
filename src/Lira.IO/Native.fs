namespace Lira.IO

open System
open System.IO
open System.Text
open System.Text.RegularExpressions
open Lira

type NativeInput =
    {
        Blocks: Map<NativeDoc, string>
        Names: Map<CaseId, string>
        Loads: LoadRow array
        RsuRows: float array array
    }

    member x.Text n = x.Blocks |> Map.tryFind (NativeDoc n) |> Option.defaultValue ""

    member x.Rows n =
        (x.Text n).Split('/', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
        |> Array.map (fun v -> Regex.Split(v, @"\s+"))

module Native =
    let private blocks required (text: string) =
        let parts = Regex.Matches(text, @"(?m)^[ \t]*\(\s*(\d+)\s*/")

        require
            (parts.Count > 0 && String.IsNullOrWhiteSpace(text.Substring(0, parts[0].Index)))
            "Неизвестный заголовок исходного текста."

        let mutable docs = Map.empty

        for i in 0 .. parts.Count - 1 do
            let m = parts[i]
            let id = intText m.Groups[1].Value
            let start = m.Index + m.Length

            let stop =
                if i + 1 < parts.Count then
                    parts[i + 1].Index
                else
                    text.Length

            require (not (Map.containsKey (NativeDoc id) docs)) $"Повторный документ {id}."
            let mutable body = text.Substring(start, stop - start).Trim()

            if id = 3 && not (body.EndsWith(')')) then
                let extra = Regex.Match(body, @"(?s)^(.*?\))\s*(\{13\s*/[^{}]*\})$")
                require extra.Success "Неизвестные данные после документа 3."
                body <- extra.Groups[1].Value
                docs <- Map.add (NativeDoc -13) extra.Groups[2].Value docs

            require (body.EndsWith(')') && not (Regex.IsMatch(body, @"(?m)^[ \t]*[{]"))) $"Не завершён документ {id}."
            docs <- Map.add (NativeDoc id) (body.Substring(0, body.Length - 1).Trim()) docs

        require
            (required |> List.forall (NativeDoc >> (fun k -> Map.containsKey k docs)))
            "Неполная схема или неизвестный формат."

        docs

    let headerFields (header: string) =
        let fields = Regex.Matches(header, @"(?:^|(?<=/))\s*(\d+)\s*;([^/]*)/")

        fields
        |> Seq.map (fun m -> intText m.Groups[1].Value, Regex.Replace(m.Groups[2].Value.Trim(), @"\s+", " "))
        |> Seq.toList

    let private parseWith required (raw: string) =
        let input =
            {
                Blocks = blocks required (raw.TrimStart('\uFEFF').ReplaceLineEndings("\n"))
                Names = Map.empty
                Loads = [||]
                RsuRows = [||]
            }

        let header = headerFields (input.Text 0)
        let field key = header |> List.choose (fun (n, v) -> if n = key then Some v else None)
        require (field 33 = [ "M 1 CM 100 T 1 C 1" ]) "Нужны единицы текстовой схемы M 1 CM 100 T 1 C 1."

        let names =
            let namesField = Regex.Matches(input.Text 0, @"(?:^|[\n/])\s*39\s*;([^/]+)")
            require (namesField.Count <= 1) "Повтор поля 39 с именами загружений."

            [
                for m in namesField do
                    for item in Regex.Matches(m.Groups[1].Value, @"(\d+)\s*:\s*([^;]*);") ->
                        CaseId(positiveId "загружения" item.Groups[1].Value), item.Groups[2].Value.Trim()
            ]

        require ((Map.ofList names).Count = names.Length) "Повтор номера загружения."
        let values = Collections.Generic.Dictionary<int, float array>()

        for row in input.Rows 7 do
            let id = intText row[0]
            require (values.TryAdd(id, Array.map number row[1..])) "Повтор кода величины нагрузки."

        let loads =
            input.Rows 6
            |> Array.map (fun row ->
                require (row.Length = 5) "Неподдерживаемая строка документа 6."
                let key = intText row[3]
                require (values.ContainsKey key) $"Не найдена величина нагрузки {key} в документе 7."

                {
                    Target = intText row[0]
                    Code = intText row[1]
                    Direction = intText row[2]
                    Case = CaseId(intText row[4])
                    Values = values[key]
                })

        { input with
            Names = Map.ofList names
            Loads = loads
            RsuRows = input.Rows 8 |> Array.map (Array.map number)
        }

    let parse raw = parseWith [ 0; 1; 3; 4 ] raw
    let parseForBalance raw = parseWith [ 0; 1; 4; 5 ] raw
    let read path = File.ReadAllText(path, UTF8Encoding(false, true)) |> parse

    let rowJson row =
        let (CaseId c) = row.Case

        Obj
            [
                "target", Int row.Target
                "code", Int row.Code
                "direction", Int row.Direction
                "case", Int c
                "values", J.nums row.Values
            ]

    let readback (input: NativeInput) =
        let names = [ for KeyValue(CaseId n, name) in input.Names -> string n, Str name ]

        Obj
            [
                "units", Str "tf"
                "length", Str "m"
                "names", Obj names
                "loads", J.list rowJson input.Loads
                "rsuRows", J.list J.nums input.RsuRows
            ]

    let fmt (value: float) = (finite "тексте ЛИРЫ" value).ToString("g12", inv)

    let private body title (input: NativeInput) (plan: Plan) (loads: LoadRow array) =
        let without key (text: string) = Regex.Replace(text, @"(?m)(^|(?<=/))\s*" + string key + @"\s*;[^/]*/", "")
        let withField key value text = (without key text).TrimEnd() + $"\n{key}; {value}/\n"
        let lines values = values |> String.concat "\n"
        let names = plan.Cases |> Array.mapi (fun i c -> $"{i + 1}: {c.Name} ;") |> lines

        let header =
            "1; " + title + "/ " + (without 1 (input.Text 0)).TrimStart()
            |> withField 39 ("\n" + names + "\n")
            |> if plan.Rsu.Length = 0 then without 8 else withField 8 "1 "

        let emit vals = Array.map fmt vals |> String.concat " "

        let data =
            input.Blocks
            |> Map.remove (NativeDoc -13)
            |> Map.remove (NativeDoc 8)
            |> Map.add (NativeDoc 0) header
            |> Map.add
                (NativeDoc 6)
                (loads
                 |> Array.mapi (fun i r ->
                     let (CaseId c) = r.Case
                     $"{r.Target} {r.Code} {r.Direction} {i + 1} {c} /")
                 |> lines)
            |> Map.add (NativeDoc 7) (loads |> Array.mapi (fun i r -> $"{i + 1} {emit r.Values} /") |> lines)

        let all =
            if plan.Rsu.Length = 0 then
                data
            else
                data
                |> Map.add (NativeDoc 8) (plan.Rsu |> Array.map (fun row -> emit row.Row + " /") |> lines)

        [
            for KeyValue(NativeDoc n, block) in all do
                let appendix =
                    if n = 3 && input.Text -13 <> "" then
                        input.Text -13 + "\n"
                    else
                        ""

                yield $"( {n}/\n{block}\n )\n{appendix}"
        ]
        |> lines

    let checkLoad (geometry: Topology) (row: LoadRow) =
        let decoded =
            match geometry.System, row.Code, row.Direction, row.Values with
            | 3, 16, 3, [| q; 0.; 0.; 0. |] -> Load.Pressure(ElementId row.Target, q * 1.<tf / m^2>)
            | 3, 15, 3, [| p; x; y; 0. |] -> Load.PlatePoint(ElementId row.Target, p * 1.<tf>, x * 1.<m>, y * 1.<m>)
            | 3, code, _, _ when code <> 0 ->
                reject $"Неподдерживаемый тип нагрузки {code}, направление или привязка плиты."
            | _ -> FrameLoads.decode row

        Load.checkGeometry geometry decoded

    let build title (geometry: Topology) mode (plan: Plan) (input: NativeInput) =
        require
            (List.contains geometry.System [ 2; 3; 5 ] && mode = 0)
            "Поддержаны статические схемы 2, 3 и 5 с расчётными значениями."

        for KeyValue(_, (kind, nodes)) in geometry.Elements do
            if geometry.System = 3 then
                require (kind = 11 && nodes.Length = 4) "Для плиты нужен КЭ 11."
            else
                require (kind = 10 && nodes.Length = 2) "Нужна линейная стержневая схема КЭ 10."

        Plans.checkGeometry geometry plan

        let extra =
            input.Blocks.Keys
            |> Seq.filter (fun (NativeDoc n) -> (n < 0 || n > 8) && n <> 17 && n <> -13)
            |> Seq.toList

        require extra.IsEmpty $"Возможна потеря данных при импорте. Дополнительные документы {extra}."
        let fresh = Load.rows plan

        let loads =
            match plan.Mode with
            | ReplaceAll -> fresh
            | Extend ->
                require
                    (input.Names.Keys |> Seq.forall (fun (CaseId n) -> n <= plan.Cases.Length))
                    "Укажите все исходные загружения вместе с добавляемыми."

                require
                    (input.RsuRows.Length = 0 || plan.Rsu.Length > 0)
                    "Для существующих РСУ задайте в плане полную таблицу rsu."

                Array.iter (checkLoad geometry) input.Loads
                Array.append input.Loads fresh

        require
            (loads |> Array.forall (fun r -> List.contains r.Code [ 0; 5; 6; 7; 15; 16; 17 ]))
            "Неподдержанные типы нагрузок в исходнике."

        require
            (Set.ofArray (Array.map (fun r -> r.Case) loads) = Set.ofArray (Array.map (fun c -> c.Id) plan.Cases))
            "Есть пустые или неописанные загружения."

        body title input plan loads

    let write path (text: string) =
        use stream = File.Open(path, FileMode.CreateNew, FileAccess.Write, FileShare.None)
        use writer = new StreamWriter(stream, UTF8Encoding(true))
        writer.Write(text.ReplaceLineEndings("\r\n"))

    let compare (expected: NativeInput) (actual: NativeInput) =
        let names (x: NativeInput) = Map.map (fun _ (s: string) -> s.ToUpperInvariant()) x.Names
        require (names expected = names actual) "Изменились имена загружений."
        // ЛИРА округляет величины до 6 значащих цифр. Номера и признаки сравниваем точно.
        let same = close 1e-10 6e-6
        require (expected.Loads.Length = actual.Loads.Length) "Разное число строк нагрузок."

        match LoadMatching.tryMissing expected.Loads actual.Loads with
        | Some row ->
            let (CaseId n) = row.Case

            reject
                $"Изменились нагрузки, загружение {n}, объект {row.Target}, код {row.Code}, направление {row.Direction}."
        | None -> ()

        require (expected.RsuRows.Length = actual.RsuRows.Length) "Разное число строк РСУ."

        for i in 0 .. actual.RsuRows.Length - 1 do
            let a, b = expected.RsuRows[i], actual.RsuRows[i]

            require
                (a.Length = b.Length
                 && a.Length >= 7
                 && a[..6] = b[..6]
                 && Array.forall2 same a[7..] b[7..])
                $"Изменились РСУ, строка {i + 1}."

        for n in [ 1; 2; 3; 4; 5; 17; -13 ] do
            let clean (x: NativeInput) =
                Regex.Replace((x.Text n).Trim(), @"\s+", " ").Replace(" /", "/").Replace("/ ", "/")

            require (clean expected = clean actual) $"Изменился исходный документ {n}. Проверьте копию."

        let header (x: NativeInput) =
            headerFields (x.Text 0)
            |> List.filter (fun (n, _) -> not (List.contains n [ 1; 28; 39; 50; 51 ]))
            |> List.sort

        require (header expected = header actual) "Изменилась конфигурация схемы."

        Obj
            [
                "loadCount", Int actual.Loads.Length
                "rsuCount", Int actual.RsuRows.Length
                "caseCount", Int actual.Names.Count
                "verified", Bool true
            ]
