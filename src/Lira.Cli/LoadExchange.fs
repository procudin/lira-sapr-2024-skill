namespace Lira.Cli

open System
open System.IO
open System.Diagnostics
open System.Threading
open System.Text.RegularExpressions
open Lira
open Lira.IO
open Lira.IO.Files

module LoadExchange =
    /// Команда 5049 пишет <заголовок>.txt асинхронно в TextDataDirectory.
    let exportDraft (ctx: Context) (doc: IDocument) destination =
        let title, path = doc.Title, doc.Path

        require
            (Regex.IsMatch(title, @"^(Read24_|Test24_|LV_[\p{L}0-9_-]{1,13}_)[a-f0-9]{12}$"))
            "Для экспорта нужна активная временная копия."

        Live.confirm ctx doc path
        let folder = ctx.Install.Paths.Text
        require (Directory.Exists folder) "Проверьте каталог текстовых данных ЛИРЫ."

        require
            (Directory.EnumerateFileSystemEntries(folder, title + ".*") |> Seq.isEmpty)
            "Конфликт имён при экспорте текста."

        let source = folder </> (title + ".txt")
        fresh destination
        ctx.App.Export()
        let timer = Stopwatch.StartNew()
        let mutable previous = -1L
        let mutable ready = false

        while not ready && timer.Elapsed < ctx.Timeout do
            Thread.Sleep 200

            if File.Exists source then
                let length = FileInfo(source).Length

                if length > 0L && length = previous then
                    try
                        use stream = File.Open(source, FileMode.Open, FileAccess.Read, FileShare.None)
                        ready <- stream.Length = length
                    with :? IOException ->
                        ()

                previous <- length

        require ready $"Не дождались текста {source}. Проверьте окно ЛИРЫ."
        Live.confirm ctx doc path
        File.Move(source, destination, false)

    let private initial ctx work readRsn =
        let folder = newFolder (ctx.Scratch </> ("loads_" + guid ()))
        let system = work.Doc.SystemLabel
        let ids = Tables.standard system @ (if readRsn then [ 24 ] else [])

        let state =
            work.Cache.Snapshot ctx work.Doc ids TableRequest.Required
            |> J.update [ "system", Int system; "mode", Int work.Doc.LoadValues ]

        let current =
            if ctx.Visible then
                let saved = Live.completeRead ctx work 0
                Live.saveState ctx saved None |> ignore
                saved
            else
                work

        let text = folder </> "source.txt"
        exportDraft ctx current.Doc text

        if ctx.Visible then
            Live.clean ctx current

        current, folder, state, Native.read text

    let read ctx source newView saveRaw =
        Models.withCopy ctx source (ViewRequest.Work newView) (fun work ->
            let w, folder, state, input = initial ctx work true

            let raw =
                Native.readback input
                |> J.update [ "rsn", state["rsn"]; "sha256", Str w.Source.Hash ]

            w.Cache.Inputs <- Some raw

            let model =
                state
                |> J.update
                    [
                        "systemLabel", state["system"]
                        "loadValues", state["mode"]
                        "sha256", Str w.Source.Hash
                        "units", J.units w.Cache.Units
                        "version", Str ctx.Install.Version
                        "title", Str(stem w.Source.Path)
                    ]

            J.save (folder </> "model.json") model
            J.save (folder </> "readback.json") raw
            let extra = saveRaw folder
            let loads = J.set "textFile" (Str(folder </> "source.txt")) raw
            Models.complete ctx "read-loads" w ([ "source", Str w.Source.Path; "loads", loads ] @ extra))

    let private applyPlan ctx (cache: Cache) (doc: IDocument) state (plan: Plan) =
        let path = doc.Path

        let update n rows =
            cache.RequireMetres ctx
            Live.confirm ctx doc path
            let key = InputTable n
            let actual = cache.Read doc key (Replace rows)
            Tables.assertRows key rows actual
            actual

        let stiff = J.toRows (J.get "stiffnesses" state)
        // Формат текста не переносит все поля каталога сечений.
        update 9 stiff |> ignore

        let cases =
            if plan.Rsu.Length = 0 then
                None
            else
                let rows = cache.Read doc (InputTable 25) Read
                require (rows.Length = plan.Cases.Length) "Изменилось число загружений."

                for i, row in Array.indexed rows do
                    require (Cell.int row[0] = i + 1) "Неверный порядок загружений в таблице 25."
                    row[3] <- Cell.Text(Duration.label plan.Rsu[i].Kind)

                Some(update 25 rows)

        if plan.Rsn.Length > 0 then
            cache.RequireMetres ctx
            Live.confirm ctx doc path

            cache.Read doc (InputTable 24) (Transform(Dcl.fill plan))
            |> Dcl.verify plan
            |> ignore

        cases

    let private reload (cache: Cache) (doc: IDocument) state cases plan =
        let numbers = Tables.core @ (if Tables.isFrame doc.SystemLabel then Tables.bars else [])
        cache.Reset()

        for n in numbers do
            let table = InputTable n
            let actual = cache.Read doc table Read
            Tables.assertRows table (J.toRows (J.get (Tables.key table) state)) actual
            cache.Set table (J.rows actual)

        match cases with
        | Some expected ->
            let key = InputTable 25
            let final = cache.Read doc key Read
            Tables.assertRows key expected final
            cache.Set key (J.rows final)
        | None -> ()

        let rsn = cache.Read doc (InputTable 24) Read |> Dcl.verify plan |> Plans.combinations
        cache.Set (InputTable 24) rsn
        J.strings (numbers |> List.map (InputTable >> Tables.key)), rsn

    let private closePrevious (ctx: Context) previous current =
        Live.clean ctx current

        if
            same previous.Doc.Path previous.File.Path
            && not previous.Doc.Modified
            && same (hash previous.File.Path) previous.File.Hash
            && (Live.record ctx previous.File.Path).IsSome
        then
            previous.Doc.Close()
        else
            ctx.Note "Исходная вкладка изменилась во время импорта и оставлена открытой. Сверьте обе схемы."

        Live.clean ctx current

    let revise (ctx: Context) source newView target plan =
        ctx.CheckTarget target
        require (ctx.App.Units.Geometry = 0) "Для привязки нагрузок нужны метры."

        Models.withCopy ctx source (ViewRequest.Work newView) (fun work ->
            work.Cache.RequireMetres ctx
            let old, folder, state, input = initial ctx work (plan.Rsn.Length = 0)
            let system, mode, description = old.Doc.SystemLabel, old.Doc.LoadValues, old.Doc.Description
            J.save (folder </> "model.json") state

            if plan.Mode = Extend && plan.Rsn.Length = 0 && J.count "rsn" state > 0 then
                reject "Для существующих РСН задайте в плане полную матрицу rsn."

            let title = "Plan24_" + guid ()
            let file = folder </> (title + ".txt")
            let geometry = Model.topology system 1.0<m> state
            Native.build title geometry mode plan input |> Native.write file

            let draft =
                if ctx.Visible then
                    Live.newFile ctx (stem target)
                else
                    folder </> ("Test24_" + guid () + ".lir")

            ctx.CheckTarget draft
            let next = old.Cache

            let confirmSettings (doc: IDocument) =
                require (doc.SystemLabel = system && doc.LoadValues = mode) "Изменился признак схемы или тип нагрузок."

            if ctx.Visible then
                Live.clean ctx old

            Live.beforeWrite ctx old
            let mutable doc = ctx.App.Import file
            let mutable closed = false

            try
                require (doc.Title = title) "ЛИРА не открыла подготовленный текст."
                Live.confirm ctx doc doc.Path
                confirmSettings doc

                if description <> "" then
                    doc.Description <- description

                let cases = applyPlan ctx next doc state plan
                Live.confirm ctx doc doc.Path
                fresh draft
                next.RequireMetres ctx
                doc.SaveAs draft
                Live.confirm ctx doc draft
                require (not doc.Modified) "Не удалось сохранить черновик."
                let digest = hash draft

                if not ctx.Visible then
                    doc.Close()
                    closed <- true
                    doc <- Live.openCopy ctx draft
                    closed <- false

                confirmSettings doc
                let before = next.Created
                let tables, rsn = reload next doc state cases plan

                let current =
                    let w = { old with Doc = doc; File = { Path = draft; Hash = digest }; Cache = next }
                    if ctx.Visible then Live.completeRead ctx w before else w

                let after = folder </> "roundtrip.txt"
                exportDraft ctx doc after
                let readback = Native.read after

                let report =
                    Native.compare (Native.read file) readback
                    |> J.update
                        [
                            "rsn", rsn
                            "roundtrip", Str after
                            "tables", tables
                            "checkedBy",
                            Str(
                                if ctx.Visible then
                                    "liveTablesAndText"
                                else
                                    "reopenedAndText"
                            )
                            if ctx.Visible then
                                "working", Str draft
                        ]

                next.Inputs <- Some(Native.readback readback)

                if ctx.Visible then
                    Live.clean ctx current

                Live.sourceUnchanged old.Source
                ctx.CheckTarget target
                next.RequireMetres ctx
                copy draft current.File.Hash target
                let fresh = { current with Source = { Path = target; Hash = current.File.Hash } }

                if ctx.Visible then
                    closePrevious ctx old fresh

                let result =
                    Models.complete
                        ctx
                        "loads"
                        fresh
                        [ "source", Str old.Source.Path; "file", Str target; "loads", report ]

                if ctx.Visible then
                    J.set "session" (J.set "documentChanged" (Bool true) result["session"]) result
                else
                    result
            finally
                if not ctx.Visible && not closed && (same doc.Path draft || doc.Title = title) then
                    doc.Close())
