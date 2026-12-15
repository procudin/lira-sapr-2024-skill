namespace Lira.Cli

open System
open System.IO
open System.Text.RegularExpressions
open Lira
open Lira.IO
open Lira.IO.Files

type SolveOptions =
    {
        File: string
        Results: string
        Plan: VersionedFile option
        Rsu: bool
        Rsn: bool
        Snapshot: bool
        Reactions: bool
        Report: bool
        Archive: bool
    }

module Solve =
    let configure planPath requested options =
        require (requested |> List.forall (fun c -> c = "rsu" || c = "rsn")) "Неизвестный вид сочетания."
        require (List.distinct requested = requested) "Повтор вида сочетания."

        let plan, combinations =
            match planPath with
            | None -> None, requested
            | Some path ->
                let digest = hash path
                let parsed = J.read path |> Plans.validate
                verifyHash path digest "План изменился при чтении."

                let kinds =
                    [
                        if parsed.Rsu.Length > 0 then
                            "rsu"
                        if parsed.Rsn.Length > 0 then
                            "rsn"
                    ]

                require
                    (requested.IsEmpty || Set.ofList requested = Set.ofList kinds)
                    "Список сочетаний не соответствует плану проверки."

                Some { Path = path; Hash = digest }, kinds

        { options with
            Plan = plan
            Rsu = List.contains "rsu" combinations
            Rsn = List.contains "rsn" combinations
        }

    let validate options =
        options.Plan
        |> Option.iter (fun plan -> verifyHash plan.Path plan.Hash "План изменился после проверки.")

        checkResults options.File options.Results

        if options.Archive then
            require
                (Regex.IsMatch(stem options.File, "^[a-zA-Z0-9_-]+$"))
                "Для архива используйте латинские буквы, цифры, дефис или подчёркивание."

    /// Независимые проверки выполняются даже при ошибке соседней проверки.
    let postprocess options =
        let fields = ResizeArray<string * Json>()
        let problems = ResizeArray<string>()
        let folder = options.Results

        let attempt action =
            try
                action ()
            with ex ->
                problems.Add(errorText ex)

        let saved = folder </> "plan.json"
        options.Plan |> Option.iter (fun plan -> copy plan.Path plan.Hash saved)
        Snapshot.sealInputs folder

        match options.Plan with
        | Some _ ->
            attempt (fun () ->
                let check = Check.run (J.read saved |> Plans.validate) folder
                J.save (folder </> "check.json") check
                fields.Add("verification", check)

                if J.str "status" check <> "ok" then
                    problems.Add "Не подтверждено совпадение с планом. См. check.json.")
        | None -> ()

        if options.Reactions then
            attempt (fun () ->
                let path = folder </> "reactions.json"
                let result = Reactions.run folder
                J.save path result

                let summary =
                    [
                        for key in [ "status"; "max_abs"; "counts"; "warnings"; "errors" ] do
                            match J.tryGet key result with
                            | Some v -> yield key, v
                            | None -> ()
                    ]

                fields.Add("reactions", Obj(("file", Str path) :: summary))

                if J.str "status" result <> "ok" then
                    problems.Add "Проверка опорных реакций требует внимания. См. reactions.json.")

        if options.Report then
            attempt (fun () -> fields.Add("report", Report.save folder (folder </> "report.html")))

        List.ofSeq fields, List.ofSeq problems

    let private processResults (ctx: Context) work options snapshot files =
        let folder, file = options.Results, options.File
        let problems = ResizeArray<string>()
        let fields = ResizeArray<string * Json>()

        match snapshot with
        | Some data ->
            let digest = hash file
            let saved = folder </> "model.json"
            J.save saved (J.set "sha256" (Str digest) data)
            fields.Add("snapshot", Str saved)
            let native = ctx.Install.Paths.Data </> (stem file + ".txt")
            let text = folder </> "input.txt"

            if File.Exists native then
                File.Copy(native, text, false)

                try
                    let readback =
                        Native.read text
                        |> Native.readback
                        |> J.update [ "sha256", Str digest; "rsn", J.fallback "rsn" J.empty data ]

                    work.Cache.Inputs <- Some readback
                    J.save (folder </> "readback.json") readback
                with ex ->
                    if options.Plan.IsSome || options.Reactions then
                        problems.Add(errorText ex)
                    else
                        ctx.Note(errorText ex)
            elif options.Plan.IsSome || options.Reactions then
                problems.Add "Не найден входной файл решателя."
        | None -> ()

        let checks, issues = postprocess options
        fields.AddRange checks
        problems.AddRange issues

        if options.Archive then
            try
                let result = Artifacts.archive ctx.App file folder files ctx.Timeout

                let note =
                    "В 2024 R2.3 упаковка может показать сообщение TemplatesPaneView.cpp. Сверены оглавление и хеши модели, протокола и полных CSV."

                fields.Add(
                    "archive",
                    if ctx.Visible then
                        J.set "note" (Str note) result
                    else
                        result
                )
            with ex ->
                problems.Add(errorText ex)

        List.ofSeq fields, List.ofSeq problems

    let solve (ctx: Context) source newView options =
        validate options
        ctx.CheckTarget options.File
        let file, folder = options.File, options.Results
        ensureDir (parent file)
        let work = Live.attach ctx source (ViewRequest.Work newView)
        let system = work.Doc.SystemLabel
        let mutable running = false

        try
            let snap =
                if options.Plan.IsSome || options.Snapshot || options.Reactions || options.Report then
                    Some(Live.snapshot ctx work (stem file))
                else
                    None

            if work.Cache.Created = 0 then
                Live.clean ctx work

            let required = Artifacts.required options.Rsu options.Rsn
            Live.beforeWrite ctx work
            work.Doc.EnableCsv required
            ctx.CheckTarget file
            Live.sourceUnchanged work.Source
            let saved = Live.saveWorking ctx work true
            Live.clean ctx saved
            ensureDir folder
            checkResults file folder
            copy saved.File.Path saved.File.Hash file
            Live.clean ctx saved
            running <- true
            let run = ctx.App.Analyze(file, ctx.Timeout)

            running <-
                match run.End with
                | TimedOut
                | Stopped _
                | Finished 2 -> true
                | _ -> false

            let ready =
                if run.End = Finished 0 then
                    Artifacts.awaitRelease ctx.Timeout file
                else
                    Ok()

            let output =
                match run.End, ready with
                | Finished _, Ok() -> Artifacts.collect ctx.Install.Paths.Work (stem file) folder required
                | _ -> Artifacts.empty

            let raw =
                let summary = Artifacts.summarize required run output

                match ready with
                | Ok() -> summary
                | Error reason -> J.update [ "status", Str "incomplete"; "message", Str reason ] summary

            let fields, problems =
                if J.str "status" raw = "ok" then
                    processResults ctx saved options snap output
                else
                    [], []

            let analysis =
                if problems.IsEmpty then
                    raw
                else
                    raw
                    |> J.update [ "status", Str "incomplete"; "message", Str(String.concat " " problems) ]

            let status = J.str "status" analysis
            Live.sourceUnchanged saved.Source

            let details =
                [
                    "action", Str "solve"
                    "status", Str status
                    "version", Str ctx.Install.Version
                    "systemLabel", Int system
                    "units", J.units work.Cache.Units
                    "file", Str file
                    "source", Str saved.Source.Path
                    "analysis", analysis
                    if ctx.Visible then
                        let result =
                            if running then
                                None
                            elif status = "ok" then
                                Live.saveState ctx saved (Some file)
                            else
                                // Прошлый результат остаётся доступен focus, но не относится к этой попытке.
                                Live.saveState ctx saved None |> ignore
                                None

                        "session", Live.session ctx saved running result
                    "messages", J.strings ctx.Notes
                ]

            Obj(details @ fields)
        finally
            if not ctx.Visible && not running && same work.Doc.Path work.File.Path then
                work.Doc.Close()
