namespace Lira.IO

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open Lira

type internal ViewGroup = { Shifts: ResizeArray<int * Json>; Forces: ResizeArray<int * int * Json> }

module internal ReportGroups =
    open Viewer

    let private titles model plan back =
        let labels = Dictionary<string * int, string>()
        let factors = Dictionary<int, Json>()

        let readCase fromTable i item =
            match item with
            | Arr row when fromTable && row.Length > 1 -> labels[("case", id row[0])] <- text row[1]
            | Obj _ -> labels[("case", id (J.fallback "id" (Int(i + 1)) item))] <- text (J.fallback "name" Null item)
            | _ -> ()

        entries "cases" model |> Array.iteri (readCase true)

        for k, v in J.fallback "names" (Obj []) back |> J.props do
            labels[("case", Csv.id k)] <- text v

        entries "cases" plan |> Array.iteri (readCase false)

        for data in [ model; plan; back ] do
            entries "rsn" data
            |> Array.iteri (fun i item ->
                match item with
                | Obj _ ->
                    let k = id (J.fallback "id" (Int(i + 1)) item)
                    let name = text (J.fallback "name" Null item)

                    if name <> "" then
                        labels[("rsn", k)] <- name

                    match J.tryGet "factors" item with
                    | Some(Arr values) -> factors[k] <- values |> Array.map real |> J.nums
                    | _ -> ()
                | _ -> ())

        labels, factors

    let private collect folder (view: ViewModel) (labels: Dictionary<string * int, string>) warn =
        let groups = Dictionary<string * int, ViewGroup>()
        let mutable mismatch = false

        let groupNumber mode caption =
            if mode = "rsu" then
                0
            else
                let m = Regex.Match(caption, @"^(\d+)(?:\s|$|\()")
                require m.Success $"Нельзя определить номер по подписи «{caption}»."
                let n = Csv.id m.Groups[1].Value
                let offset = caption.IndexOf(" - ", StringComparison.Ordinal)

                if offset >= 0 then
                    let name = caption.Substring(offset + 3).Trim()
                    let key = mode, n

                    if name <> "" then
                        match labels.TryGetValue key with
                        | true, old when Files.same old name -> ()
                        | true, old ->
                            mismatch <- mismatch || old <> ""
                            labels[key] <- name
                        | false, _ -> labels[key] <- name

                n

        for code in [ 5; 6; 23; 58; 8 ] do
            let mode =
                if code = 5 || code = 6 then "case"
                elif code = 8 then "rsu"
                else "rsn"

            let disp = code = 5 || code = 23

            let family =
                if disp then Displacement
                elif view.Plate then PlateForce
                else BarForce

            let seen = HashSet<int * int * int>()

            for row in Csv.read folder (CsvTable code) family (code = 5 || code = 6) do
                let optional key = if row.Header.ContainsKey key then row[key] else ""

                try
                    let gid = groupNumber mode row.Third

                    if not row.Heading then
                        let rid = Csv.id row["ID"]
                        let obj = Csv.id (row[if disp then "УЗЕЛ" else "ЭЛЕМ"])

                        require
                            ((if disp then view.Nodes else view.Bars).ContainsKey obj)
                            $"В model.json отсутствует объект № {obj}."

                        let section =
                            if disp then
                                0
                            elif view.Plate then
                                require
                                    (List.contains (row["УЗЕЛ"].ToUpperInvariant()) [ "C"; "С" ])
                                    "Ожидались усилия в центре пластин C."

                                1
                            else
                                Csv.id (row[if code = 8 then "НС" else "СЕЧ"])

                        if not disp && code <> 8 then
                            let column = optional (if view.Plate then "ТИП ЭЛЕМ" else "КОЭ/ТИП КЭ")
                            let kind = (column.Split('/') |> Array.last).Trim()

                            require
                                (not (Regex.IsMatch(kind, "^[0-9]+$")) || intText kind = view.Kinds[obj])
                                $"Тип элемента № {obj} отличается от model.json."

                        let unique = if code = 8 then rid, 0, 0 else gid, obj, section

                        if not (seen.Add unique) then
                            reject $"Повтор результата {unique}."

                        let values =
                            Components.fields family
                            |> Array.map (fun k ->
                                match optional k with
                                | "" -> Null
                                | x -> Num(real (Str x)))

                        require (values |> Array.exists ((<>) Null)) "Пустая строка результата."

                        let result =
                            [|
                                yield Int obj
                                if not disp then
                                    yield (if view.Plate then Str "C" else Int section)
                                yield! values
                                if code = 8 then
                                    yield Int rid

                                    for k in [ "ЗАГРУЖЕНИЯ"; "Г"; "КРТ"; "СТ"; "КС" ] do
                                        yield Str(optional k)
                            |]
                            |> Arr

                        let key = mode, gid

                        if not (groups.ContainsKey key) then
                            groups[key] <- { Shifts = ResizeArray(); Forces = ResizeArray() }

                        if disp then
                            groups[key].Shifts.Add(obj, result)
                        else
                            groups[key].Forces.Add(obj, section, result)
                with Rejected msg ->
                    reject $"{row.Where}. {msg}"

        if mismatch then
            warn "Часть названий отличалась от плана. Использованы подписи выгрузки."

        require (groups.Count > 0) "Нет результатов."
        groups

    let private incomplete (view: ViewModel) (group: ViewGroup) =
        let observed = group.Forces |> Seq.countBy (fun (n, _, _) -> n) |> Map.ofSeq

        group.Shifts.Count <> view.Nodes.Count
        || observed.Count <> view.Bars.Count
        || view.Counts
           |> Map.exists (fun n expected -> observed.TryFind n <> Some expected)
        || group.Forces
           |> Seq.exists (fun (n, section, _) -> view.Counts.TryFind n |> Option.exists (fun count -> section > count))

    let read folder view model plan back warn =
        let labels, factors = titles model plan back
        let groups = collect folder view labels warn

        for mode, title in [ "case", "загружений"; "rsn", "РСН" ] do
            let absent =
                [
                    for m, i in labels.Keys do
                        if m = mode && not (groups.ContainsKey(mode, i)) then
                            yield i
                ]
                |> List.sort

            if not absent.IsEmpty then
                let numbers = absent |> List.map string |> String.concat ", "
                warn $"В выгрузке нет результатов для {title} с номерами [{numbers}]."

        let mutable count = 0
        let results = Dictionary<string * int, Json>()

        for KeyValue((mode, gid) as key, group) in groups do
            let name = if labels.ContainsKey key then labels[key] else ""

            if mode <> "rsu" && incomplete view group then
                count <- count + 1

            let u = group.Shifts |> Seq.sortBy fst |> J.list snd

            let f =
                group.Forces
                |> Seq.sortBy (fun (e, s, _) -> e, s)
                |> J.list (fun (_, _, v) -> v)

            results[key] <-
                Obj
                    [
                        "mode", Str mode
                        "id", Int gid
                        "u", u
                        "f", f
                        "name", Str name
                        if mode = "rsn" && factors.ContainsKey gid then
                            "factors", factors[gid]
                    ]

        if count > 0 then
            warn $"Неполные наборы перемещений или усилий — {count}. Пропуски не заменены нулями."

        results
