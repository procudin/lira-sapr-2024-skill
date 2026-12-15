namespace Lira.IO

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open Lira
open Lira.IO.Files

module Report =
    let private read folder name required =
        let file = folder </> name

        if not required && not (File.Exists file) then
            Obj []
        else
            let data = J.read file
            J.props data |> ignore
            data

    let private checkSummary check warn =
        if check = Obj [] then
            Null
        else
            let counts = J.fallback "counts" (Obj []) check
            let value key = J.fallback key Null counts
            let status = J.fallback "status" (Str "не указан") check |> J.asString
            let a, b, zero = value "mismatches", value "rsu_mismatches", value "zero_limited"
            let shown x = if x = Null then "—" else Viewer.text x

            if Viewer.present zero then
                warn
                    $"Часть значений проверена с учётом отсечения малых чисел при экспорте CSV. Число таких сравнений — {shown zero}."

            if status <> "ok" || Viewer.present a || Viewer.present b then
                warn
                    $"Проверка check.json — {status}. Расхождения РСН / РСУ — {shown a} / {shown b}. См. подробности в check.json."

            Obj [ "status", Str status; "delta", a; "deltaRsu", b; "zero", zero ]

    let private matchLabel key data expectedKey expected =
        match J.tryGet key data, J.tryGet expectedKey expected with
        | Some(Str a), Some(Str b) when a <> "" && b <> "" -> require (same a b) $"Не совпадают подписи «{a}» и «{b}»."
        | _ -> ()

    let private attachReactions model (view: ViewModel) (groups: Dictionary<string * int, Json>) data warn =
        let mutable status = J.fallback "status" Null data
        let valid s = s = Str "ok" || s = Str "review"
        let units, counts = J.fallback "units" (Obj []) data, J.fallback "counts" (Obj []) data
        let unitIs key unit = J.fallback key Null units = Str unit
        let size key count = J.fallback key (Int count) counts = Int count
        let verified = J.fallback "input_checked" Null data = Bool true

        if status = Str "review" then
            warn "Реакции требуют ручной проверки. См. предупреждения в reactions.json."

        if not (valid status) then
            warn "Опорные реакции скрыты. Проверка не пройдена или статус неизвестен. См. reactions.json."
            Str "failed"
        elif view.Plate || J.fallback "systemLabel" (Int view.Label) data <> Int view.Label then
            warn "Реакции не показаны. Требуется совпадающая стержневая схема."
            Null
        elif not (unitIs "force" "kN" && unitIs "moment" "kN*m") then
            warn "В reactions.json неизвестные единицы. Реакции скрыты."
            Null
        elif not (size "nodes" view.Nodes.Count && size "elements" view.Bars.Count) then
            warn "Число узлов или элементов отличается от reactions.json. Реакции скрыты."
            Null
        else
            matchLabel "model" data "title" model

            if not verified then
                status <- Str "review"
                warn "В reactions.json нет подтверждения сверки с input.txt."

            let staged = Dictionary<string * int, Json>()

            for mode, key in [ "case", "cases"; "rsn", "rsn" ] do
                for item in Viewer.entries key data do
                    let group = mode, Viewer.id (J.get "id" item)

                    if groups.ContainsKey group && valid (J.fallback "status" Null item) then
                        require (not (staged.ContainsKey group)) "Повтор результата."
                        matchLabel "name" item "name" groups[group]

                        match J.tryGet "factors" item, J.tryGet "factors" groups[group] with
                        | Some a, Some b -> require (J.equal a b) "Отличаются коэффициенты РСН."
                        | _ -> ()

                        if J.str "status" item = "review" then
                            status <- Str "review"

                        let reactions = SortedDictionary<int, Json>()

                        for row in Viewer.entries "reactions" item do
                            let i = Viewer.id (J.get "node" row)

                            let v =
                                Arr
                                    [|
                                        yield Int i
                                        for k in Statics.components do
                                            yield Num(Viewer.real row[k])
                                    |]

                            require
                                (view.Fixed.ContainsKey i && reactions.TryAdd(i, v))
                                "Неизвестный или повторный номер опоры."

                        if reactions.Count > 0 && reactions.Count = view.Fixed.Count then
                            let part field =
                                let values = J.fallback field (Obj []) item

                                Statics.components
                                |> J.list (fun k ->
                                    match J.fallback k Null values with
                                    | Null -> Null
                                    | x -> Num(Viewer.real x))

                            let balance = J.list part [ "external"; "support_sum"; "residual"; "tolerance" ]

                            staged[group] <-
                                groups[group]
                                |> J.update
                                    [
                                        "r", Arr(Array.ofSeq reactions.Values)
                                        "balance", balance
                                        if mode = "rsn" && J.tryGet "source" item = Some(Str "superposition_6") then
                                            "reactionSource", Str "superposition_6"
                                    ]

            if status = Str "review" && J.str "status" data = "ok" && verified then
                warn "Для части вариантов реакций требуется ручная проверка."

            if staged.Count <> (groups.Keys |> Seq.filter (fst >> ((<>) "rsu")) |> Seq.length) then
                warn "Часть вариантов не имеет полного набора реакций. Для них таблица опор скрыта."
                status <- Str "review"
            // Публикуем значения только после проверки всего файла реакций.
            for KeyValue(k, group) in staged do
                groups[k] <- group

            status

    let load folder =
        let digest = Snapshot.capture folder
        let model, plan = read folder "model.json" true, read folder "plan.json" false
        let back, check = read folder "readback.json" false, read folder "check.json" false
        let warnings = ResizeArray<string>()
        Snapshot.confirm folder model back
        let view = Viewer.geometry model warnings.Add
        let groups = ReportGroups.read folder view model plan back warnings.Add

        let current name data =
            if Snapshot.agrees digest model data then
                data
            else
                warnings.Add $"Входные данные изменились. Сохранённый результат {name} не относится к этой выгрузке."
                Obj [ "status", Str "failed" ]

        let summary = checkSummary (current "check.json" check) warnings.Add

        let reaction =
            if not (File.Exists(folder </> "reactions.json")) then
                Null
            else
                try
                    let data = read folder "reactions.json" true |> current "reactions.json"
                    attachReactions model view groups data warnings.Add
                with
                | Rejected reason ->
                    warnings.Add $"Не удалось сопоставить reactions.json со схемой. {reason} Реакции не показаны."
                    Str "failed"
                | :? IOException
                | :? IndexOutOfRangeException ->
                    warnings.Add "Не удалось прочитать reactions.json. Реакции не показаны."
                    Str "failed"

        let loads = Viewer.loads back view (fun n -> groups.ContainsKey("case", n)) warnings.Add

        let title =
            match J.fallback "title" Null model with
            | Str name when name <> "" -> name
            | _ -> DirectoryInfo(full folder).Name

        Snapshot.unchanged folder digest

        Obj(
            view.Fields
            @ [
                "title", Str title
                "reaction", reaction
                "loads", loads
                "groups", Arr(Array.ofSeq groups.Values)
                "warnings", J.strings warnings
                "check", summary
            ]
        )

    let private asset name =
        let assembly = typeof<ViewModel>.Assembly

        use stream =
            assembly.GetManifestResourceStream("Lira." + name)
            |> nonNull $"Нет встроенного файла {name}."

        use reader = new StreamReader(stream, Encoding.UTF8)
        reader.ReadToEnd().ReplaceLineEndings("\n")

    let document data =
        // Содержимое исходной схемы попадает только в JSON, текст не может закрыть тег script.
        let payload =
            (J.encode data)
                .Replace("<", @"\u003c")
                .Replace(">", @"\u003e")
                .Replace("&", @"\u0026")
                .Replace("\u2028", @"\u2028")
                .Replace("\u2029", @"\u2029")

        let js = asset "viewer.js"
        let digest = Encoding.UTF8.GetBytes js |> SHA256.HashData |> Convert.ToBase64String
        (asset "template.html").Replace("@@HASH@@", digest).Replace("@@JS@@", js).Replace("@@DATA@@", payload)

    let save folder path =
        let extension = Path.GetExtension(path: string) |> nonNull "Имя отчёта."
        require (same extension ".html" || same extension ".htm") "Укажите расширение .html."
        fresh path
        let data = load folder
        let page = document data
        ensureDir (parent (full path))
        use output = File.Open(path, FileMode.CreateNew, FileAccess.Write, FileShare.None)
        use writer = new StreamWriter(output, UTF8Encoding(false))
        writer.Write page

        Obj
            [
                "file", Str path
                "nodes", Int(J.count "nodes" data)
                "elements", Int(J.count "bars" data)
                "groups", Int(J.count "groups" data)
                "warnings", data["warnings"]
            ]
