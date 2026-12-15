namespace Lira.Com

open Lira
open System
open System.Threading
open System.Collections.Concurrent
open System.Runtime.InteropServices

module private Tables =
    let cell (v: obj | null) =
        match v with
        | null -> Cell.Empty
        | :? string as s -> Cell.Text s
        | :? int as n -> Cell.Integer n
        | :? int16 as n -> Cell.Integer(int n)
        | :? float as n -> Cell.Real(finite "COM" n)
        | :? single as n -> Cell.Real(finite "COM" (float n))
        | other -> reject $"Неизвестный тип ячейки {other.GetType().Name}."

    let read (table: ITable) =
        let mutable data: obj | null = null
        table.GetContents(&data)

        match data with
        | null -> [||]
        | :? Array as a when a.Length = 0 -> [||]
        | :? Array as a when a.Rank = 2 ->
            let r0, c0 = a.GetLowerBound 0, a.GetLowerBound 1

            Array.init (a.GetLength 0) (fun r ->
                Array.init (a.GetLength 1) (fun c -> cell (a.GetValue(r0 + r, c0 + c))))
        | _ -> reject "COM вернул таблицу неизвестного формата."

    let run (doc: IDoc) (InputTable kind) edit =
        let tables = doc.AllTables
        let index = tables.ItemCount
        let name = "com24_" + Guid.NewGuid().ToString("N").Substring(0, 10)

        let pars =
            if kind = 24 then
                box [| box "1(ID=1)"; 7; ""; 0; 0; "1"; "1"; "1"; 0; 0; 0; 1; 0 |]
            else
                null

        let table = tables.CreateNewItem(kind, pars, 0, name, -1)

        if Object.ReferenceEquals(table, null) then
            raise (TableUnavailable $"Недоступна таблица {kind}.")

        try
            if kind = 24 then
                let mutable p: obj | null = null
                table.GetParameters(&p)

                match p with
                | :? Array as a when a.Length >= 2 && Convert.ToInt32(a.GetValue(a.GetLowerBound(0) + 1)) = 7 -> ()
                | _ -> reject "РСН требуют профиля СП 20.13330.2011/2016."

            let post (rows: Rows) =
                require (rows.Length > 0) "Пустая замена таблицы запрещена."
                let lines = rows |> Array.map (Array.map Cell.text >> String.concat "\t")
                table.SetContents(String.concat "\r\n" lines)
                let mutable errors: string | null = ""

                if not (table.Apply(&errors)) then
                    reject $"ЛИРА отклонила таблицу {kind}. {errors}"

                table.RefillFromModel()

            match edit with
            | Read -> ()
            | Replace rows -> post rows
            | Transform f -> post (f (read table))

            read table
        finally
            if tables.ItemCount > index && tables.Item(index).Name = name then
                tables.Delete index
            else
                reject "Состав таблиц изменился извне. Операция прервана."

type private Document(doc: IDoc) =
    do require (not (Object.ReferenceEquals(doc, null))) "ЛИРА не вернула документ."

    interface IDocument with
        member _.Title = doc.Title
        member _.Path = doc.PathName |> Option.ofObj |> Option.defaultValue ""
        member _.SystemLabel = doc.SystemLabel
        member _.LoadValues = doc.LoadsValsType

        member _.Description
            with get () = doc.Description |> Option.ofObj |> Option.defaultValue ""
            and set value = doc.Description <- value

        member _.Modified = doc.IsModified()

        member _.CurrentCase
            with get () = CaseId doc.CurrentLoadCase
            and set (CaseId n) = doc.CurrentLoadCase <- n

        member _.Save() = doc.Save false
        member _.SaveAs path = doc.SaveAs(path, false)
        member _.Close() = doc.Close()
        member _.Table(table, edit) = Tables.run doc table edit

        member _.DeadWeight factor =
            doc.SetDeadWeightLoad(32, single factor)
            |> Option.ofObj
            |> Option.defaultValue ""

        member _.Select(nodes, clear, ids) =
            let part = if nodes then 1 else 0

            if clear then
                doc.Unselect("all", part) |> ignore

            if ids.Length = 0 then
                ""
            else
                doc.Select(String.Join(" ", ids), part)
                |> Option.ofObj
                |> Option.defaultValue ""

        member _.EnableCsv kinds =
            let ids = kinds |> Array.map (fun (CsvTable n) -> n)
            doc.SetGenerateCsvTables(false, Type.Missing)
            doc.SetGenerateCsvTables(true, ids)
            let mutable tables: obj | null = null
            let enabled = doc.GetGenerateCsvTables(&tables)

            let actual =
                match tables with
                | :? Array as arr -> arr |> Seq.cast<obj> |> Seq.map Convert.ToInt32 |> Seq.sort |> Seq.toArray
                | _ -> [||]

            require (enabled && Array.sort ids = actual) "ЛИРА не подтвердила список CSV."

/// Приложение живёт дольше команды. UnLock разрешён только собственному изолированному процессу.
type Session private (app: IApp) =
    static member Connect(install: Installation) =
        let cls =
            Type.GetTypeFromProgID(install.ProgId, true)
            |> nonNull "Не найден COM-класс ЛИРА-САПР."

        let app = Activator.CreateInstance(cls) |> nonNull "Не удалось подключиться к ЛИРЕ."
        Session(app :?> IApp)

    /// UnLock разрешает выгрузку сервера лишь после освобождения всех COM-объектов.
    /// Вызывается один раз при выходе собственного дочернего процесса, никогда в Live.
    member internal _.ReleaseOwned() =
        // Ссылки на таблицы и документы уже вышли из области действия задания.
        GC.Collect()
        GC.WaitForPendingFinalizers()
        GC.Collect()
        GC.WaitForPendingFinalizers()
        app.UnLock()
        Marshal.FinalReleaseComObject(app) |> ignore

    interface ISession with
        member _.Units =
            let u = app.MeasurementUnits

            {
                Geometry = u.Geometry
                Sections = u.Sections
                Force = u.Forces1
                ForceLength = u.Forces2
                Loads = u.Loads1
                Displacements = u.Displacements
            }

        member _.Documents = Array.init app.DocumentCount (fun i -> Document(app.Document(i)) :> IDocument)

        member _.Active =
            app.ActiveDocument
            |> Option.ofObj
            |> Option.map (fun d -> Document(d) :> IDocument)

        member _.Open(path) =
            let mutable notes: string | null = ""
            let doc = app.OpenDocument(path, false, true, &notes)
            Document(doc) :> IDocument, (notes |> Option.ofObj |> Option.defaultValue "")

        member _.Create(title, system, desc, mode) = Document(app.CreateNewDocument(title, system, desc, mode))
        member _.Import(path) = Document(app.ImportFile(path, ""))
        member _.Export() = app.StartCmd 5049
        member _.StartZip(path, file) = app.StartZip(path, file, 3)

        member _.Analyze(path, timeout) =
            let iid = Guid("e924822b-99a9-427a-83c6-78b691ad59c8")
            let stages = ConcurrentQueue<int>()
            use doneSignal = new ManualResetEventSlim()
            let mutable status = TimedOut

            let finish result =
                status <- result
                doneSignal.Set()

            let handlers =
                [
                    1, Action<int>(stages.Enqueue)
                    2, Action<int>(Finished >> finish)
                    3, Action<int>(Stopped >> finish)
                ]

            let registered = ResizeArray<int * Action<int>>()

            try
                for id, callback in handlers do
                    ComEventsHelper.Combine(app, iid, id, callback)
                    registered.Add(id, callback)

                if app.StartAnalysis path then
                    doneSignal.Wait(timeout) |> ignore
                else
                    status <- Declined

                { Stages = stages.ToArray(); End = status }
            finally
                for id, callback in registered do
                    ComEventsHelper.Remove(app, iid, id, callback) |> ignore
