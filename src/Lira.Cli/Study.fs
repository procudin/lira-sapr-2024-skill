namespace Lira.Cli

open System.IO
open Lira
open Lira.IO
open Lira.IO.Files

module Study =
    let private previousModel (job: Job) (active: ViewRecord) =
        let file = active.File.Path + ".study.json"

        if not (File.Exists file) then
            None
        else
            let meta = J.read file
            let prior = J.str "model" meta

            let matches =
                same (J.str "source" meta) active.Source.Path
                && same (J.str "digest" meta) active.Source.Hash
                && same (J.str "loads" meta) job.Hashes["loads"]
                && File.Exists prior
                && File.Exists active.Source.Path
                && same (hash active.Source.Path) active.Source.Hash

            if not matches then
                None
            else
                use stream = File.OpenRead prior

                if same (hashStream stream) (J.str "hash" meta) then
                    Some(active.Source.Path, J.int "count" meta, J.read prior)
                else
                    None

    let private revision ctx job model =
        let changes (source, count, previous) =
            Prepare.changes previous model |> Option.map (fun rows -> source, count, rows)

        Live.checkActive ctx false
        |> Option.bind (previousModel job)
        |> Option.bind changes

    let private remember (ctx: Context) (job: Job) count session =
        let tab = J.str "active" session
        let source = J.str "source" session
        let recd = Live.checkActive ctx false |> expect "Нет активной модели после расчёта."
        require (same recd.File.Path tab && same recd.Source.Path source) "Сменилась рабочая копия после расчёта."
        Live.sourceUnchanged recd.Source
        job.Verify()

        let info =
            Obj
                [
                    "source", Str source
                    "digest", Str recd.Source.Hash
                    "model", Str(job.Path "model")
                    "hash", Str job.Hashes["model"]
                    "loads", Str job.Hashes["loads"]
                    "count", Int count
                ]

        J.atomic (tab + ".study.json") info

    let private requireSuccess stage result =
        let notes = J.array "messages" result |> Array.map J.asString |> String.concat " "
        require (J.str "status" result = "ok") $"Проверьте этап «{stage}». {notes}"

    let private stats (session: Json) = Obj [ "created", session["tablesCreated"]; "reused", session["tablesReused"] ]

    let private assemble (ctx: Context) (job: Job) newView frame =
        let model, loads = J.read (job.Path "model"), J.read (job.Path "loads")
        job.Verify()
        let suffix = guid ()
        let label = job.Name.Substring(0, min 11 job.Name.Length)
        let path part = job.Scratch </> $"{label}_{part}_{suffix}.lir"
        let loaded = path "L"

        let reuse =
            if ctx.Visible && frame && not newView then
                revision ctx job model
            else
                None

        match reuse with
        | Some(source, count, rows) ->
            let session = [ "reusedGeometry", Bool true; "reusedLoads", Bool true ]
            let fields = [ "units", J.units ctx.App.Units ]

            if rows.Length = 0 then
                source, count, ("method", Str "sameModel") :: fields, session
            else
                ensureDir job.Scratch
                let patch = Obj [ "nodes", Arr rows ]
                J.save (job.Scratch </> "move.json") patch
                let change = Models.change ctx source false loaded (Model.validate false patch)
                requireSuccess "перемещение узлов" change

                let extra =
                    [
                        "method", Str "moveNodes"
                        "changedNodes", J.list (J.asArray >> Array.head) rows
                        "checkedTables", change["verifiedTables"]
                    ]

                loaded, count, extra @ fields, ("changeTables", stats change["session"]) :: session
        | None ->
            let geometry = path "G"
            let data = Model.validate true model
            let plan = Plans.validate loads
            let created = Models.change ctx "" newView geometry data
            requireSuccess "построение модели" created
            let applied = LoadExchange.revise ctx geometry false loaded plan
            requireSuccess "приложение нагрузок" applied
            require (J.boolean "verified" applied["loads"]) "Назначение нагрузок не подтверждено."

            let session =
                if not ctx.Visible then
                    []
                else
                    [
                        "steps",
                        J.ints [ J.int "process" created["session"]; J.int "process" applied["session"]; ctx.Owner.Pid ]
                        "geometry", J.get "active" created["session"]
                        "loaded", J.get "active" applied["session"]
                    ]

            let fields = [ "method", Str "build"; "created", created["verifiedTables"]; "units", created["units"] ]
            loaded, J.int "loadCount" applied["loads"], fields, session

    let private run (options: Options) (baseCtx: Context) first (job: Job) =
        let ctx = { baseCtx with Scratch = job.Scratch; Notes = ResizeArray() }
        let frame = Tables.isFrame (J.int "systemLabel" job.Audit)

        let settings =
            {
                File = job.Result
                Results = job.Folder </> "results"
                Plan = None
                Rsu = false
                Rsn = false
                Snapshot = true
                Reactions = frame && not (options.Has "skipreactions")
                Report = true
                Archive = options.Has "archive"
            }
            |> Solve.configure (Some(job.Path "loads")) []

        Solve.validate settings
        ctx.CheckTarget job.Result
        let source, count, fields, extra = assemble ctx job (first && options.NewView) frame
        job.Verify()
        let calc = Solve.solve ctx source false settings
        let status = J.str "status" calc
        let review = J.count "messages" calc > 0 || J.int "warningCount" job.Audit > 0
        let final = if status = "ok" && review then "review" else status

        let summary =
            [
                "status", Str final
                "loadCount", Int count
                for key in [ "file"; "analysis"; "verification"; "archive"; "report"; "reactions"; "messages" ] do
                    match J.tryGet key calc with
                    | Some v -> key, v
                    | None -> ()
                if ctx.Visible then
                    let session = calc["session"]

                    if status = "ok" && frame then
                        remember ctx job count session

                    "session", J.update (("solveTables", stats session) :: extra) session
            ]

        J.update (fields @ summary) job.Prepared

    let execute (options: Options) =
        let jobs = Batch.prepare options
        let folder = options.Path "outdir"
        let offline = Batch.offline folder jobs

        if options.Has "dryrun" then
            offline "dryRun"
        else
            Host.exclusive (fun () ->
                let state = Host.status options.Mode
                let running = J.boolean "running" state

                match options.Mode with
                | Quiet when running -> offline "alreadyRunning"
                | Live when running && not (J.boolean "visible" state) -> offline "notVisible"
                | Live when J.boolean "blocked" state -> offline "dialog"
                | Live when
                    not options.NewView
                    && J.array "documents" state
                       |> Array.exists (fun d ->
                           J.boolean "active" d
                           && not (J.boolean "workingCopy" d && J.boolean "unchanged" d))
                    ->
                    offline "anotherDocument"
                | mode ->
                    Host.connect options (fun ctx ->
                        if mode <> Live then
                            require
                                (ctx.App.Documents.Length = 0)
                                "Для расчёта нужен свободный сеанс. Входные файлы сохранены."

                        let result = Batch.execute folder jobs (run options ctx)

                        if mode = Shared then
                            J.set "session" (Obj [ "mode", Str "Shared"; "isolated", Bool false ]) result
                        else
                            result))
