namespace Lira.Cli

open System.IO
open Lira
open Lira.IO
open Lira.IO.Files

module Sync =
    let capture (ctx: Context) path includeUnsaved output results =
        let record =
            Live.record ctx path
            |> expect "Для sync нужен точный path рабочей вкладки Live текущей задачи и сеанса."

        let doc = ctx.Active
        Live.confirm ctx doc path
        let dirty = doc.Modified

        require
            (not dirty || includeUnsaved)
            "Есть несохранённые изменения. Сохраните их или явно добавьте -IncludeUnsaved для подхвата."

        require (List.contains doc.SystemLabel [ 2; 3; 5 ]) "Подхват проверяется для признаков схемы 2, 3 и 5."
        require (not (same record.Source.Path path)) "Рабочая вкладка совпадает с исходником."
        Live.sourceUnchanged record.Source
        let digest = hash path
        let saved = digest <> record.File.Hash
        let id = guid ()
        let folder = defaultArg results (ctx.Workspace </> ("sync_" + id))
        let target = defaultArg output (folder </> ("Sync24_" + id + ".lir"))
        let backup = folder </> ("Backup24_" + id + ".lir")
        require (not (same target folder || same target backup)) "Конфликт имён копии и снимка."
        ctx.CheckTarget target
        newFolder folder |> ignore
        let cache = Cache(ctx.App.Units, initiallyModified = dirty)
        cache.Restore record

        let before =
            Obj
                [
                    "tables", cache.Tables
                    "inputs", defaultArg cache.Inputs Null
                    "file", Str record.Source.Path
                    "sha256", Str record.Source.Hash
                ]

        J.save (folder </> "before.json") before
        // Старые строки пригодны только для сравнения. Все таблицы читаем заново.
        cache.Reset()
        copy path digest backup
        Live.confirm ctx doc path
        require (doc.Modified = dirty) "Состояние вкладки изменилось перед чтением. Повторите status."

        let work =
            {
                Doc = doc
                File = { Path = path; Hash = digest }
                Source = record.Source
                Cache = cache
                Reused = true
            }

        let text, check = folder </> "source.txt", folder </> "verify.txt"
        LoadExchange.exportDraft ctx doc text
        let raw = Native.read text |> Native.readback
        require (dirty || not doc.Modified) "Схема изменилась во время экспорта. Проверьте вкладку."
        let snapshot = Live.snapshot ctx work (stem target)
        cache.Inputs <- Some raw
        Live.confirm ctx doc path
        LoadExchange.exportDraft ctx doc check

        require
            (hash text = hash check)
            $"Исходные данные изменились между чтениями. Подхват остановлен. Снимки в {folder}."
        // РСН могут отсутствовать в тексте. Повторяем чтение в отдельной временной таблице.
        let again = cache.Read doc (InputTable 24) Read |> Dcl.read |> Plans.combinations
        require (J.equal snapshot["rsn"] again) "Изменились сочетания РСН во время подхвата."
        Live.sourceUnchanged record.Source
        require (ctx.App.Units = cache.Units) "Во время подхвата изменились единицы измерения."
        let current = Live.saveWorking ctx work saved
        let publish = dirty || saved || output.IsSome

        let source =
            if publish then
                { current.File with Path = target }
            else
                record.Source

        let model = J.update [ "sha256", Str source.Hash; "title", Str(stem source.Path) ] snapshot
        let readback = J.update [ "sha256", Str source.Hash; "rsn", snapshot["rsn"] ] raw
        J.save (folder </> "model.json") model
        J.save (folder </> "readback.json") readback
        let changes = Diff.compare before model readback
        J.save (folder </> "changes.json") changes

        require
            (publish || J.props changes["counts"] |> List.isEmpty)
            $"Изменилась таблица без признака ручной правки. Проверьте {folder} и повторите sync с новым -OutFile."

        Live.clean ctx current
        Live.sourceUnchanged record.Source

        if publish then
            ctx.CheckTarget target
            copy path current.File.Hash target

        let fresh = { current with Source = source }

        if J.count "unknown" changes > 0 then
            ctx.Note "Нет сопоставимого предыдущего снимка по части данных. См. changes.unknown."
        // Неизвестный исходный снимок — ожидаемое состояние для первой синхронизации.
        Models.complete
            ctx
            "sync"
            fresh
            [
                "file", Str source.Path
                "results", Str folder
                "previous", Str record.Source.Path
                "backup", Str backup
                "savedChanges", Bool saved
                "includedUnsaved", Bool dirty
                "published", Bool publish
                "changes", Diff.preview changes
            ]
        |> J.set "status" (Str "ok")
