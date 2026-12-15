namespace Lira.Cli

open System
open System.IO
open System.Text.RegularExpressions
open Lira
open Lira.IO
open Lira.IO.Files

type UiMode =
    | Live
    | Shared
    | Quiet

/// Для фокуса нужна уже открытая вкладка. Файл результата может указывать на неё
/// при показе, но не может быть исходником для редактирования или нового расчёта.
[<RequireQualifiedAccess>]
type ViewRequest =
    | Work of newView: bool
    | Display of newView: bool
    | FocusActive

    member x.NewView =
        match x with
        | Work create
        | Display create -> create
        | FocusActive -> false

    member x.AcceptResult =
        match x with
        | Work _ -> false
        | Display _
        | FocusActive -> true

[<RequireQualifiedAccess>]
type TableRequest =
    | Required
    | Inspect of refresh: bool

type Context =
    {
        App: ISession
        Install: Installation
        Owner: Instance
        Mode: UiMode
        Root: string
        Scratch: string
        Timeout: TimeSpan
        Notes: ResizeArray<string>
    }

    member x.Visible = x.Mode = Live
    member x.Workspace = x.Root </> "work" </> "lira24_live"

    member x.CheckTarget path =
        checkTarget x.Install.Paths path

        require
            (x.App.Documents |> Array.forall (fun d -> not (same d.Title (stem path))))
            "Документ с таким именем уже открыт."

    member x.Note text =
        if not (String.IsNullOrEmpty text) then
            x.Notes.Add text

    member x.Active = x.App.Active |> expect "Нет активного документа."
    member x.Status = if x.Notes.Count = 0 then "ok" else "review"

    member x.Confirm (doc: IDocument) path =
        require
            (same doc.Path path
             && x.App.Active
                |> Option.exists (fun active -> same active.Path path && same active.Title doc.Title))
            "Активная рабочая копия сменилась. Возврат к предыдущему документу не выполнялся."

type VersionedFile = { Path: string; Hash: string }

type ViewRecord =
    {
        File: VersionedFile
        Source: VersionedFile
        Result: VersionedFile option
        TableHash: string option
    }

/// Кеш принадлежит одной проверенной версии рабочего файла и одному набору единиц.
type Cache(units: Measurements, ?initiallyModified: bool) =
    let initialDirty = defaultArg initiallyModified false
    let mutable tables = Map.empty<InputTable, Json>
    let mutable created = 0
    let mutable reused = 0
    member _.Units = units

    member _.CheckUnits(ctx: Context) =
        require (ctx.App.Units = units) "Единицы измерения изменились во время операции."

    member x.RequireMetres(ctx: Context) =
        require (units.Geometry = 0) "Задайте единицы геометрии в метрах. Настройки программы не менялись."
        x.CheckUnits ctx

    member _.Created = created
    member _.Reused = reused
    member val Inputs: Json option = None with get, set
    member _.Tables = Obj [ for KeyValue(key, value) in tables -> Tables.key key, value ]

    member _.Set key value =
        if Tables.stable key then
            tables <- Map.add key value tables

    member _.Invalidate key = tables <- Map.remove key tables

    member x.Reset() =
        tables <- Map.empty
        x.Inputs <- None

    member _.Read (doc: IDocument) table edit =
        let data = doc.Table(table, edit)
        created <- created + 1
        data

    member x.Snapshot (ctx: Context) (doc: IDocument) ids request =
        let path = doc.Path

        let get (InputTable n as key) =
            if request = TableRequest.Inspect true then
                x.Invalidate key

            match tables.TryFind key with
            | Some value ->
                reused <- reused + 1
                value
            | None ->
                ctx.Confirm doc path
                x.CheckUnits ctx
                // После создания первой таблицы ЛИРА сама может установить Modified.
                if created = 0 then
                    require
                        (doc.Modified = initialDirty)
                        "Вкладка изменилась до чтения таблиц. Проверьте status и ручные правки."

                try
                    let rows = x.Read doc key Read
                    ctx.Confirm doc path

                    let value =
                        if n = 24 then
                            Dcl.read rows |> Plans.combinations
                        else
                            J.rows rows

                    x.Set key value
                    value
                with TableUnavailable msg ->
                    ctx.Confirm doc path

                    if request = TableRequest.Required then
                        reject msg

                    ctx.Note $"Таблица {n} недоступна или пуста. {msg}"
                    Null

        Obj
            [
                for n in Seq.distinct ids do
                    let t = InputTable n
                    yield Tables.key t, get t
            ]

    member x.Restore(record: ViewRecord) =
        let file = record.File.Path + ".tables.json"

        match record.TableHash with
        | Some digest when File.Exists file && same (hash file) digest ->
            let previous = J.read file

            if
                same (J.str "sha256" previous) record.File.Hash
                && J.equal (J.parse (J.str "units" previous)) (J.units units)
            then
                for n in 2..32 do
                    let key = InputTable n
                    J.tryGet (Tables.key key) previous["tables"] |> Option.iter (x.Set key)

                x.Inputs <- J.tryGet "inputs" previous |> Option.filter ((<>) Null)
        | _ -> ()

    member x.Save(file: VersionedFile) =
        if tables.IsEmpty then
            None
        else
            let path = file.Path + ".tables.json"

            let data =
                Obj
                    [
                        "sha256", Str file.Hash
                        "units", Str(J.encode (J.units units))
                        "tables", x.Tables
                        match x.Inputs with
                        | Some input ->
                            "inputs", Obj [ for k in [ "units"; "length"; "loads"; "rsuRows" ] -> k, input[k] ]
                        | None -> ()
                    ]

            J.atomic path data
            Some(hash path)

type Working = { Doc: IDocument; File: VersionedFile; Source: VersionedFile; Cache: Cache; Reused: bool }

module Live =
    let private recordPath file = file + ".live.json"
    let private keyPattern = Regex(@"^LV_[\p{L}0-9_-]{1,13}_([a-f0-9]{12})\.lir$", RegexOptions.IgnoreCase)

    let private assertLocal (ctx: Context) file =
        for path in [ file; parent file; ctx.Workspace ] do
            require
                (not ((File.GetAttributes path).HasFlag FileAttributes.ReparsePoint))
                "Рабочая копия или её каталог ссылаются на другой объект."

    let record (ctx: Context) path =
        let m = keyPattern.Match(leaf path)

        if
            not ctx.Visible
            || not m.Success
            || not (same path (ctx.Workspace </> m.Groups[1].Value </> leaf path))
            || not (File.Exists(recordPath path))
        then
            None
        else
            let info = J.read (recordPath path)

            if
                not (
                    same (J.str "file" info) path
                    && J.int "process" info = ctx.Owner.Pid
                    && J.str "start" info = ctx.Owner.Started
                )
            then
                None
            else
                assertLocal ctx path

                Some
                    {
                        File = { Path = path; Hash = J.str "sha256" info }
                        Source = { Path = J.str "source" info; Hash = J.str "sourceHash" info }
                        Result =
                            J.tryGet "result" info
                            |> Option.map (fun v -> { Path = J.asString v; Hash = J.str "resultHash" info })
                        TableHash = J.tryGet "tableHash" info |> Option.map J.asString
                    }

    let newFile (ctx: Context) label =
        let id = guid ()
        let safe = Regex.Replace(label, @"[^\p{L}0-9_-]", "_")

        let name =
            if safe.Length = 0 then
                "Model"
            else
                safe.Substring(0, min 13 safe.Length)

        let file = ctx.Workspace </> id </> $"LV_{name}_{id}.lir"
        ctx.CheckTarget file
        newFolder (parent file) |> ignore
        file

    let confirm (ctx: Context) doc path = ctx.Confirm doc path

    let clean ctx work =
        confirm ctx work.Doc work.File.Path

        require
            (not work.Doc.Modified && same (hash work.File.Path) work.File.Hash)
            "Вкладка изменилась во время команды. Проверьте status и ручные правки."

    let sourceUnchanged (source: VersionedFile) =
        verifyHash source.Path source.Hash "Сохранённая версия изменилась вне этой операции."

    /// Временная таблица может установить Modified. Это не отменяет проверок
    /// обеих файловых версий, единиц и активной вкладки до каждой операции записи.
    let beforeWrite (ctx: Context) (work: Working) =
        verifyHash work.File.Path work.File.Hash "Файл рабочей копии изменился извне. Запись отменена."
        sourceUnchanged work.Source
        work.Cache.CheckUnits ctx
        confirm ctx work.Doc work.File.Path

    let saveWorking ctx work force =
        beforeWrite ctx work

        if force || work.Doc.Modified then
            work.Doc.Save()

        confirm ctx work.Doc work.File.Path
        require (not work.Doc.Modified) "ЛИРА не подтвердила сохранение рабочей копии."
        { work with File = { work.File with Hash = hash work.File.Path } }

    /// Создание временной таблицы может поставить признак изменения даже при чтении.
    /// При попадании в кеш этот признак принадлежит пользователю и сохранять нельзя.
    let completeRead ctx work createdBefore =
        let saved =
            if work.Cache.Created > createdBefore then
                saveWorking ctx work false
            else
                work

        clean ctx saved
        saved

    let saveState (ctx: Context) work resultFile =
        clean ctx work
        sourceUnchanged work.Source
        work.Cache.CheckUnits ctx
        let path = work.File.Path
        assertLocal ctx path

        let result =
            match resultFile with
            | Some file -> Some { Path = file; Hash = hash file }
            | None ->
                record ctx path
                |> Option.bind (fun prev -> if prev.Source = work.Source then prev.Result else None)

        let marker =
            Obj
                [
                    "process", Int ctx.Owner.Pid
                    "start", Str ctx.Owner.Started
                    "file", Str path
                    "source", Str work.Source.Path
                    "sha256", Str work.File.Hash
                    "sourceHash", Str work.Source.Hash
                    match result with
                    | Some file ->
                        "result", Str file.Path
                        "resultHash", Str file.Hash
                    | _ -> ()
                    match work.Cache.Save work.File with
                    | Some digest -> "tableHash", Str digest
                    | None -> ()
                ]

        let tmp = path + "." + guid () + ".tmp"
        J.save tmp marker
        clean ctx work
        sourceUnchanged work.Source
        File.Move(tmp, recordPath path, true)
        result

    let session (ctx: Context) work running result =
        Obj
            [
                "mode", Str(string ctx.Mode)
                "process", Int ctx.Owner.Pid
                "window", Long ctx.Owner.Window
                "reused", Bool work.Reused
                "isolated", Bool(ctx.Mode = Quiet)
                "closed", Bool false
                "active", Str work.File.Path
                "source", Str work.Source.Path
                "tablesCreated", Int work.Cache.Created
                "tablesReused", Int work.Cache.Reused
                if not running then
                    "documentCount", Int ctx.App.Documents.Length
                match result with
                | Some(f: VersionedFile) -> "result", Str f.Path
                | None -> ()
            ]

    let snapshot ctx work title =
        let sys = work.Doc.SystemLabel

        work.Cache.Snapshot ctx work.Doc (Tables.result sys) TableRequest.Required
        |> J.update
            [
                "units", J.units work.Cache.Units
                "title", Str title
                "version", Str ctx.Install.Version
                "systemLabel", Int sys
                "loadValues", Int work.Doc.LoadValues
            ]

    let describe (ctx: Context) =
        let active = ctx.App.Active

        let info (doc: IDocument) =
            let path, title, modified = doc.Path, doc.Title, doc.Modified
            let state = record ctx path

            Obj
                [
                    "title", Str title
                    "path", Str path
                    "modified", Bool modified
                    "workingCopy", Bool state.IsSome
                    "active", Bool(active |> Option.exists (fun a -> same a.Path path && same a.Title title))
                    match state with
                    | Some r ->
                        "source", Str r.Source.Path
                        "unchanged", Bool(not modified && File.Exists path && same (hash path) r.File.Hash)
                    | None -> ()
                ]

        ctx.App.Documents |> J.list info

    let checkActive (ctx: Context) newView =
        match ctx.App.Active with
        | None ->
            require (ctx.App.Documents.Length = 0) "Нет активного документа. Проверьте состояние окна ЛИРЫ."
            None
        | Some _ when newView -> None
        | Some _ when not ctx.Visible ->
            reject "Для этого режима требуется свободный сеанс. Открытые документы оставлены без изменений."
        | Some doc ->
            let r =
                record ctx doc.Path
                |> expect "Активна другая схема. Для новой отдельной рабочей копии явно укажите -NewView."

            require
                (not doc.Modified && same (hash r.File.Path) r.File.Hash)
                "Рабочая копия изменена вручную. Для явного подхвата используйте sync с путём активной рабочей копии."

            Some r

    let openCopy (ctx: Context) file =
        let doc, notes = ctx.App.Open file
        ctx.Note notes
        confirm ctx doc file
        require (not doc.Modified) "ЛИРА открыла копию с изменениями. Проверьте сообщения перед продолжением."
        doc

    let attach (ctx: Context) source (request: ViewRequest) =
        require
            (File.Exists source
             && same (Path.GetExtension(source: string) |> nonNull "Путь не задан.") ".lir")
            "Нужен файл .lir."

        for doc in ctx.App.Documents do
            if same doc.Path source && doc.Modified then
                reject "У открытого исходника есть несохранённые изменения. Проверьте sync -IncludeUnsaved."

        let input = { Path = source; Hash = hash source }
        let cache = Cache(ctx.App.Units)

        match checkActive ctx request.NewView with
        | Some r ->
            let isAlias (f: VersionedFile) = same f.Path input.Path && same f.Hash input.Hash

            require
                (isAlias r.Source
                 || isAlias r.File
                 || (request.AcceptResult && Option.exists isAlias r.Result))
                "Другая версия уже открыта или исходник изменился. Укажите актуальный путь либо -NewView."

            sourceUnchanged r.Source
            cache.Restore r
            let work = { Doc = ctx.Active; File = r.File; Source = r.Source; Cache = cache; Reused = true }
            clean ctx work
            work
        | None ->
            require (request <> ViewRequest.FocusActive) "Для показа нужна активная рабочая копия."

            let path =
                if ctx.Visible then
                    newFile ctx (stem source)
                else
                    ctx.Scratch </> ("Read24_" + guid () + ".lir")

            ctx.CheckTarget path
            copy source input.Hash path

            let work =
                {
                    Doc = openCopy ctx path
                    File = { input with Path = path }
                    Source = input
                    Cache = cache
                    Reused = false
                }

            if ctx.Visible then
                saveState ctx work None |> ignore

            work
