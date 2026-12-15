namespace Lira.Cli

open System
open System.IO
open System.Text.RegularExpressions
open Lira
open Lira.IO
open Lira.IO.Files

type Job =
    {
        Name: string
        Folder: string
        Hashes: Map<string, string>
        Audit: Json
    }

    member x.Path key = x.Folder </> (key + ".json")
    member x.Result = x.Folder </> (x.Name + ".lir")
    member x.Scratch = x.Folder </> "work"

    member x.Prepared =
        Obj
            [
                "action", Str "study"
                "status", Str "prepared"
                "name", Str x.Name
                "folder", Str x.Folder
                "audit", x.Audit
            ]

    member x.Verify() = Prepare.verify x.Folder x.Hashes

module Batch =
    let prepare (o: Options) =
        o.Check
            [
                "spec"
                "outdir"
                "name"
                "timeoutsec"
                "uimode"
                "newview"
                "archive"
                "dryrun"
                "skipreactions"
            ]

        let folder = o.Path "outdir"
        fresh folder
        let paths = o.All "spec" |> List.map full |> List.toArray
        let name = o.Default "name" ("Case_" + (guid ()).Substring(0, 10))

        require
            (Regex.IsMatch(name, @"\A[A-Za-z0-9_-]{1,28}\z"))
            "Имя задания должно содержать 1–28 латинских букв, цифр, дефисов или подчёркиваний."

        require (paths.Length > 0) "Укажите хотя бы один путь -Spec."

        require
            (paths.Length = 1 || (paths.Length <= 99 && name.Length <= 27))
            "В серии до 99 заданий и до 27 символов в общем имени."

        o.NewView |> ignore
        o.Mode |> ignore
        o.Timeout |> ignore
        let catalog = Profiles.catalog ()

        let prepared =
            paths
            |> Array.mapi (fun idx source ->
                let label =
                    if paths.Length = 1 then
                        name
                    else
                        name + "_" + (idx + 1).ToString("00", inv)

                let path = if paths.Length = 1 then folder else folder </> label

                let input =
                    try
                        Meshing.read source |> Prepare.build catalog
                    with ex ->
                        reject $"Не удалось подготовить задание {label}. {errorText ex}"

                { Name = label; Folder = path; Hashes = Map.empty; Audit = input.Audit }, input)

        if not (o.Has "dryrun") then
            let install = Com.Installation.detect ()

            for job, _ in prepared do
                checkTarget install.Paths job.Result

        if prepared.Length > 1 then
            newFolder folder |> ignore

        prepared
        |> Array.map (fun (job, input) -> { job with Hashes = Prepare.save job.Folder input })

    let private summary folder requested (items: Json array) =
        if requested = 1 then
            items[0]
        else
            let states = items |> Array.map (J.str "status")
            let status = states |> Array.tryFindBack ((<>) "ok") |> Option.defaultValue "ok"

            Obj
                [
                    "action", Str "series"
                    "status", Str status
                    "count", Int items.Length
                    "requested", Int requested
                    "folder", Str folder
                    "items", Arr items
                    match J.tryGet "session" (Array.last items) with
                    | Some s -> "session", J.set "requests" (Int items.Length) s
                    | None -> ()
                ]

    let offline folder (jobs: Job array) reason =
        let session = Obj [ "mode", Str "Offline"; "started", Bool false ]

        jobs
        |> Array.map _.Prepared
        |> summary folder jobs.Length
        |> J.update [ "reason", Str reason; "session", session ]

    /// После отказа решателя следующие задания остаются подготовленными.
    /// При серии из двух вариантов даже единственная завершённая строка входит в items.
    let execute folder (jobs: Job array) run =
        let replies = ResizeArray<Json>()
        let mutable active = true

        for job in jobs do
            if active then
                job.Verify()
                let result = run (replies.Count = 0) job
                replies.Add result
                J.save (job.Path "run") result
                active <- List.contains (J.str "status" result) [ "ok"; "review" ]

        let reply = summary folder jobs.Length (replies.ToArray())

        if jobs.Length > 1 then
            J.save (folder </> "series.json") reply

        reply

    /// Родитель Quiet записывает окончательный статус только после подтверждения выхода процесса.
    let saveSession result =
        match J.tryGet "action" result, J.tryGet "session" result with
        | Some(Str("series" | "study")), Some session when J.str "mode" session <> "Offline" ->
            J.save (J.str "folder" result </> "session.json") session
        | _ -> ()
