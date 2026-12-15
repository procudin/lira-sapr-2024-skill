module Lira.Cli.Program

open System
open System.Globalization
open Lira
open Lira.IO
open Lira.IO.Files

let private commands (o: Options) =
    let common = [ "uimode"; "scratch"; "timeoutsec" ]
    let visible () = require (o.Mode = Live) "Эта команда доступна только в Live."
    let run f = Host.exclusive (fun () -> Host.connect o f)
    let model creating = J.read (o.Path "spec") |> Model.validate creating

    let withTarget target f =
        let install = Com.Installation.detect ()
        checkTarget install.Paths target
        run f

    match o.Action with
    | "help"
    | "--help"
    | "-h" ->
        o.Check []
        Help.describe ()
    | "status" ->
        o.Check [ "uimode" ]
        Host.exclusive (fun () -> Host.status o.Mode)
    | "validate" ->
        o.Check [ "spec"; "patch" ]
        let raw = J.read (o.Path "spec")
        let create = not (o.Has "patch")
        Model.validate create raw |> ignore

        Obj
            [
                "status", Str "valid"
                "mode", Str(if create then "create" else "edit")
                "fields", J.strings (J.keys raw)
            ]
    | "validate-loads" ->
        o.Check [ "spec" ]

        Obj(
            ("status", Str "valid")
            :: (J.read (o.Path "spec") |> Plans.validate |> Plans.counts)
        )
    | "create"
    | "edit" ->
        let create = o.Action = "create"
        o.Check([ "spec"; "outfile"; "newview" ] @ common @ (if create then [] else [ "path" ]))
        let target, spec, newView = o.Path "outfile", model create, o.NewView
        let source = if create then "" else o.Path "path"
        withTarget target (fun ctx -> Models.change ctx source newView target spec)
    | "solve" ->
        o.Check(
            [
                "path"
                "outfile"
                "resultsdir"
                "combinations"
                "spec"
                "snapshot"
                "archive"
                "report"
                "reactions"
                "newview"
            ]
            @ common
        )

        let path, newView, target = o.Path "path", o.NewView, o.Path "outfile"
        let combos = o.List "combinations" |> List.map _.ToLowerInvariant()

        let options =
            {
                File = target
                Results = o.Path "resultsdir"
                Plan = None
                Rsu = false
                Rsn = false
                Snapshot = o.Has "snapshot"
                Reactions = o.Has "reactions"
                Report = o.Has "report"
                Archive = o.Has "archive"
            }
            |> Solve.configure (o.OptionalPath "spec") combos

        Solve.validate options
        withTarget target (fun ctx -> Solve.solve ctx path newView options)
    | "reactions" ->
        o.Check [ "resultsdir" ]
        Reactions.run (o.Path "resultsdir")
    | "report" ->
        o.Check [ "resultsdir"; "outfile" ]
        Report.save (o.Path "resultsdir") (o.Path "outfile")
    | "grid"
    | "slab" ->
        o.Check [ "spec"; "outdir" ]
        Audit.build (o.Action = "slab") (Meshing.read (o.Path "spec")) (o.Path "outdir")
    | "study" -> Study.execute o
    | "profiles" ->
        o.Check [ "family"; "prefix" ]
        Profiles.list (Profiles.catalog ()) (o.Value "family") (o.Default "prefix" "")
    | "audit" ->
        o.Check [ "spec" ]
        Meshing.read (o.Path "spec") |> Audit.model
    | "check" ->
        o.Check [ "spec"; "resultsdir" ]
        let folder = o.Path "resultsdir"
        let path = o.OptionalPath "spec" |> Option.defaultValue (folder </> "plan.json")
        Check.run (J.read path |> Plans.validate) folder
    | "export-plan" ->
        o.Check [ "resultsdir"; "outfile"; "exportunits" ]
        Export.plan (o.Path "resultsdir") (o.Path "outfile") (o.Default "exportunits" "tf")
    | "read-loads" ->
        o.Check([ "path"; "outfile"; "resultsdir"; "exportunits"; "newview" ] @ common)
        let path, newView = o.Path "path", o.NewView
        let destination, results = o.OptionalPath "outfile", o.OptionalPath "resultsdir"
        let units = o.Default "exportunits" "tf"
        results |> Option.iter fresh
        destination |> Option.iter (fun path -> Export.checkDestination path units)

        let save dir =
            [
                match results with
                | Some folder ->
                    newFolder folder |> ignore

                    for name in [ "model.json"; "readback.json"; "source.txt" ] do
                        IO.File.Copy(dir </> name, folder </> name, false)

                    "results", Str folder
                | None -> ()
                match destination with
                | Some file -> "export", Export.plan dir file units
                | None -> ()
            ]

        run (fun ctx -> LoadExchange.read ctx path newView save)
    | "loads" ->
        o.Check([ "path"; "spec"; "outfile"; "newview" ] @ common)
        let path, newView, target = o.Path "path", o.NewView, o.Path "outfile"
        let plan = J.read (o.Path "spec") |> Plans.validate
        withTarget target (fun ctx -> LoadExchange.revise ctx path newView target plan)
    | "sync" ->
        o.Check [ "path"; "includeunsaved"; "outfile"; "resultsdir"; "timeoutsec"; "uimode" ]
        visible ()
        let path, output, results = o.Path "path", o.OptionalPath "outfile", o.OptionalPath "resultsdir"
        run (fun ctx -> Sync.capture ctx path (o.Has "includeunsaved") output results)
    | "open" ->
        o.Check("path" :: "newview" :: common)
        visible ()
        let path, newView = o.Path "path", o.NewView
        run (fun ctx -> Models.show ctx path newView)
    | "focus" ->
        o.Check(
            [ "path"; "loadcase"; "selectnodes"; "selectelements"; "clearselection" ]
            @ common
        )

        visible ()
        let path = o.Path "path"

        let caseId =
            if o.Has "loadcase" then
                Some(positiveId "LoadCase" (o.Value "loadcase"))
            else
                None

        let nodes, elements = o.Ids "selectnodes" |> List.toArray, o.Ids "selectelements" |> List.toArray
        run (fun ctx -> Models.focus ctx path caseId nodes elements (o.Has "clearselection"))
    | "inspect" ->
        o.Check([ "path"; "tableids"; "refresh"; "newview" ] @ common)
        let path, newView = o.Path "path", o.NewView

        let ids =
            if o.Has "tableids" then
                o.Ids "tableids"
            else
                Tables.core @ [ 25 ]

        run (fun ctx -> Models.inspect ctx path newView ids (o.Has "refresh"))
    | other -> reject $"Неизвестная команда {other}. Используйте lira help."

[<EntryPoint>]
let main argv =
    Console.OutputEncoding <- Text.UTF8Encoding(false)
    CultureInfo.CurrentCulture <- CultureInfo.InvariantCulture
    Text.Encoding.RegisterProvider(Text.CodePagesEncodingProvider.Instance)

    try
        match argv with
        | [| "--isolated-worker"; name; digest |] -> Quiet.worker name digest commands
        | _ ->
            let result = Quiet.dispatch argv commands
            Batch.saveSession result
            printfn "%s" (J.encode result)

            match J.tryGet "status" result with
            | Some(Str "review") -> 2
            | Some(Str("failed" | "error" | "timeout" | "stopped" | "incomplete")) -> 1
            | _ -> 0
    with ex ->
        let msg = errorText ex
        let body = Obj [ "status", Str "failed"; "error", Str msg ]
        printfn "%s" (J.encode body)

        if Environment.GetEnvironmentVariable("LIRA24_TRACE") = "1" then
            eprintfn "%O" ex

        1
