namespace Lira.Cli

open System.IO
open Lira
open Lira.IO
open Lira.IO.Files

module Models =
    let reply (ctx: Context) action work fields =
        Obj(
            [
                "action", Str action
                "version", Str ctx.Install.Version
                "units", J.units work.Cache.Units
                "systemLabel", Int work.Doc.SystemLabel
                "messages", J.strings ctx.Notes
                "status", Str ctx.Status
            ]
            @ fields
        )

    let complete (ctx: Context) action work fields =
        Live.sourceUnchanged work.Source

        let live =
            if ctx.Visible then
                let result = Live.saveState ctx work None
                [ "session", Live.session ctx work false result ]
            else
                []

        reply ctx action work (live @ fields)

    let withCopy (ctx: Context) source request operation =
        let work = Live.attach ctx source request

        try
            operation work
        finally
            if not ctx.Visible && same work.Doc.Path work.File.Path then
                work.Doc.Close()

    let show ctx source newView =
        withCopy ctx source (ViewRequest.Display newView) (fun w ->
            let (CaseId n) = w.Doc.CurrentCase
            complete ctx "open" w [ "source", Str w.Source.Path; "loadCase", Int n ])

    let focus ctx source loadCase (nodes: int array) (elements: int array) clear =
        require
            (Option.isSome loadCase || nodes.Length + elements.Length > 0 || clear)
            "Выберите загружение или объекты для показа."

        withCopy ctx source ViewRequest.FocusActive (fun work ->
            let w =
                match loadCase with
                | Some id ->
                    let snapshot = work.Cache.Snapshot ctx work.Doc [ 25 ] TableRequest.Required
                    let w = Live.completeRead ctx work 0
                    Live.saveState ctx w None |> ignore

                    require
                        (J.toRows snapshot["cases"] |> Array.exists (fun r -> Cell.int r[0] = id))
                        $"Нет загружения {id}."

                    w.Doc.CurrentCase <- CaseId id
                    require (w.Doc.CurrentCase = CaseId id) $"ЛИРА не подтвердила загружение {id}."
                    w
                | None -> work

            for part, ids in [ false, elements; true, nodes ] do
                Live.confirm ctx w.Doc w.File.Path
                let missing = w.Doc.Select(part, clear, ids)

                if missing <> "" then
                    ctx.Note $"Не удалось выделить объекты {missing}."

            let (CaseId n) = w.Doc.CurrentCase
            complete ctx "focus" w [ "source", Str w.Source.Path; "loadCase", Int n ])

    let inspect ctx source newView ids refresh =
        require (List.length ids > 0 && List.forall (fun n -> n >= 2 && n <= 32) ids) "Допустимы номера таблиц 2–32."

        withCopy ctx source (ViewRequest.Work newView) (fun work ->
            let snapshot = work.Cache.Snapshot ctx work.Doc ids (TableRequest.Inspect refresh)
            let w = if ctx.Visible then Live.completeRead ctx work 0 else work
            complete ctx "inspect" w [ "source", Str w.Source.Path; "tables", snapshot ])

    let private apply ctx (work: Working) (spec: ModelSpec) (pending: Map<InputTable, Rows>) =
        let creating = spec.SystemLabel.IsSome
        let doc, cache, path = work.Doc, work.Cache, work.File.Path

        let guard () =
            if creating then
                cache.RequireMetres ctx
                Live.confirm ctx doc path
            else
                Live.beforeWrite ctx work

        let mutable checks = Map.empty

        for InputTable n as key in Tables.order do
            match pending.TryFind key with
            | None -> ()
            | Some rows ->
                Live.confirm ctx doc path

                let values =
                    if creating && List.contains n [ 4; 10; 15; 17; 22 ] then
                        Tables.merge key (cache.Read doc key Read) rows
                    else
                        rows

                guard ()
                let actual = cache.Read doc key (Replace values)
                Tables.assertRows key values actual
                checks <- Map.add key actual checks

        match spec.SelfWeight with
        | Some weight ->
            guard ()
            ctx.Note(doc.DeadWeight weight)
        | None -> ()

        checks

    let private recheck ctx (cache: Cache) doc path checks =
        cache.Reset()

        for KeyValue(key, expected) in checks do
            Live.confirm ctx doc path
            let actual = cache.Read doc key Read
            Tables.assertRows key expected actual
            cache.Set key (J.rows actual)

    let private publish (ctx: Context) (work: Working) target creating checks =
        let doc = work.Doc
        let original = work.File.Path
        work.Cache.RequireMetres ctx

        if not creating then
            Live.sourceUnchanged work.Source

        let file =
            if ctx.Visible then
                let saved =
                    if creating then
                        let path = Live.newFile ctx (stem target)
                        Live.confirm ctx doc original
                        fresh path
                        doc.SaveAs path
                        Live.confirm ctx doc path
                        require (not doc.Modified) "Не подтверждено сохранение новой схемы."
                        { Path = path; Hash = hash path }
                    else
                        (Live.saveWorking ctx work false).File

                ctx.CheckTarget target
                Live.clean ctx { work with File = saved }
                copy saved.Path saved.Hash target
                saved
            else
                let folder = newFolder (parent target </> ("Check24_" + guid ()))
                let temp = folder </> leaf target
                let system = doc.SystemLabel
                Live.confirm ctx doc original
                doc.SaveAs temp
                Live.confirm ctx doc temp
                require (not doc.Modified && File.Exists temp) "Не подтверждено сохранение новой схемы."
                doc.Close()
                let digest = hash temp
                let saved = Live.openCopy ctx temp

                try
                    require (saved.SystemLabel = system) "Изменился признак схемы."
                    recheck ctx work.Cache saved temp checks
                    Live.confirm ctx saved temp
                finally
                    if same saved.Path temp then
                        saved.Close()

                verifyHash temp digest "Схема изменилась во время повторного чтения."

                if not creating then
                    Live.sourceUnchanged work.Source

                File.Move(temp, target, false)

                if Directory.EnumerateFileSystemEntries(folder) |> Seq.isEmpty then
                    Directory.Delete folder

                { Path = target; Hash = digest }

        if not creating then
            Live.sourceUnchanged work.Source

        { work with File = file; Source = { file with Path = target } }

    let change (ctx: Context) source newView target (spec: ModelSpec) =
        let creating = spec.SystemLabel.IsSome

        require
            (ctx.App.Units.Geometry = 0)
            "Работа с координатами рассчитана на геометрию в метрах. Настройки программы не менялись."

        ctx.CheckTarget target
        ensureDir (parent target)

        let work, system =
            match spec.SystemLabel with
            | Some system ->
                Live.checkActive ctx newView |> ignore
                let cache = Cache(ctx.App.Units)
                cache.RequireMetres ctx

                let title =
                    if ctx.Visible then
                        let label = stem target

                        "LV_"
                        + label.Substring(0, min label.Length 13).Replace(' ', '_')
                        + "_"
                        + guid ()
                    else
                        stem target

                let doc = ctx.App.Create(title, system, spec.Description, spec.LoadValues)

                require
                    (doc.Title = title
                     && doc.SystemLabel = system
                     && doc.LoadValues = spec.LoadValues)
                    "ЛИРА не подтвердила параметры новой схемы."

                Live.confirm ctx doc doc.Path

                {
                    Doc = doc
                    File = { Path = doc.Path; Hash = "" }
                    Source = { Path = target; Hash = "" }
                    Cache = cache
                    Reused = false
                },
                system
            | None ->
                let w = Live.attach ctx source (ViewRequest.Work newView)
                w, w.Doc.SystemLabel

        let mutable closed = false

        try
            let doc, cache, path = work.Doc, work.Cache, work.File.Path
            cache.RequireMetres ctx

            let existing, pending =
                if creating then
                    Map.empty, spec.Tables
                else
                    let extra =
                        [
                            for KeyValue(InputTable n, _) in spec.Tables do
                                if n = 3 || n = 10 then
                                    9
                                elif List.contains n [ 15; 17; 22 ] then
                                    n
                        ]

                    let ids = [ 2; 3; 4; 10 ] @ List.distinct extra
                    let data = cache.Snapshot ctx doc ids TableRequest.Required

                    let before =
                        ids
                        |> List.map (fun n ->
                            let key = InputTable n
                            key, J.toRows data[Tables.key key])
                        |> Map.ofList

                    let changes = Tables.prepareEdit system before spec

                    if cache.Created = 0 then
                        Live.clean ctx work

                    before |> Map.filter (fun (InputTable n) _ -> List.contains n [ 2; 3; 4; 10 ]), changes

            let changed = apply ctx work spec pending
            let checks = Map.fold (fun acc key rows -> Map.add key rows acc) existing changed
            cache.Inputs <- None

            if ctx.Visible then
                if not creating && spec.Tables.Count = 1 && spec.Tables.ContainsKey(InputTable 2) then
                    cache.Set (InputTable 2) (J.rows checks[InputTable 2])
                else
                    recheck ctx cache doc path checks

            if creating && not ctx.Visible then
                fresh target
            else
                ctx.CheckTarget target

            let current = publish ctx work target creating checks
            closed <- not ctx.Visible
            let action = if creating then "create" else "edit"

            Obj
                [
                    "action", Str action
                    "version", Str ctx.Install.Version
                    "units", J.units cache.Units
                    "systemLabel", Int system
                    "status", Str ctx.Status
                    "messages", J.strings ctx.Notes
                    if not creating then
                        "source", Str work.Source.Path
                    "file", Str target
                    "checkedBy", Str(if ctx.Visible then "liveTablesAndFileHash" else "reopened")
                    "verifiedTables", J.strings (checks.Keys |> Seq.map Tables.field)
                    "nodeCount", Int checks[InputTable 2].Length
                    "elementCount", Int checks[InputTable 3].Length
                    if ctx.Visible then
                        let result = Live.saveState ctx current None
                        "session", Live.session ctx current false result
                ]
        finally
            if not ctx.Visible && not closed && same work.Doc.Path work.File.Path then
                work.Doc.Close()
