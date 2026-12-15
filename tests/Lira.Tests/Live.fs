module Lira.Tests.LiveTests

open System
open System.IO
open Xunit
open Lira
open Lira.Cli
open Lira.IO
open Lira.IO.Files

[<Theory>]
[<InlineData(true, false, "диалогом")>]
[<InlineData(false, false, "без доступного окна")>]
let ``Перед записью различаются закрытое окно и модальный диалог`` visible enabled reason =
    refused reason (fun () -> Host.requireReady visible enabled)

let private units =
    { Geometry = 0; Sections = 0; Displacements = 2; Force = 4; ForceLength = 0; Loads = 4 }

type private Tab(path: string) =
    member val Dirty = false with get, set
    member val OnSystem: unit -> unit = ignore with get, set
    member val OnSave: unit -> unit = ignore with get, set
    member val Saves = 0 with get, set
    member val CsvWrites = 0 with get, set
    member val Replace: InputTable -> Rows -> Rows = (fun _ _ -> failwith "Неожиданная запись") with get, set
    member val Read: InputTable -> Rows = (fun _ -> raise (TableUnavailable "Нет таблицы")) with get, set

    interface IDocument with
        member _.Title = stem path
        member _.Path = path

        member x.SystemLabel =
            x.OnSystem()
            2

        member _.LoadValues = 0
        member val Description = "" with get, set
        member x.Modified = x.Dirty
        member val CurrentCase = CaseId 1 with get, set

        member x.Save() =
            x.Saves <- x.Saves + 1
            x.OnSave()
            x.Dirty <- false

        member _.SaveAs _ = failwith "Неожиданная публикация"
        member _.Close() = failwith "Неожиданное закрытие"

        member x.Table(key, edit) =
            match edit with
            | Read -> x.Read key
            | Replace rows -> x.Replace key rows
            | _ -> failwith "Неожиданная запись"

        member _.DeadWeight _ = failwith "Неожиданный собственный вес"
        member _.Select(_, _, _) = failwith "Неожиданное выделение"
        member x.EnableCsv _ = x.CsvWrites <- x.CsvWrites + 1

type private Application(tab: Tab) =
    member val Active = tab :> IDocument with get, set
    member val HasDocuments = true with get, set
    member val Imports = 0 with get, set
    member val Measurements: unit -> Measurements = (fun () -> units) with get, set
    member val OnExport: unit -> unit = (fun () -> failwith "Неожиданный экспорт") with get, set
    member val OnSolve: unit -> AnalysisEnd = (fun () -> failwith "Неожиданный расчёт") with get, set

    interface ISession with
        member x.Units = x.Measurements()
        member x.Documents = if x.HasDocuments then [| x.Active |] else [||]
        member x.Active = if x.HasDocuments then Some x.Active else None
        member _.Open _ = failwith "Неожиданное открытие"
        member _.Create(_, _, _, _) = failwith "Неожиданное создание"

        member x.Import _ =
            x.Imports <- x.Imports + 1
            failwith "Неожиданный импорт"

        member x.Export() = x.OnExport()
        member _.StartZip(_, _) = failwith "Неожиданная упаковка"
        member x.Analyze(_, _) = { Stages = [| 0 |]; End = x.OnSolve() }

/// Своя временная папка, сохранённый исходник и открытая вкладка с таким же содержимым.
type private Fixture() =
    let dir = new Folder()
    let source = dir.File "original.lir"
    let path = dir.File @"work\lira24_live\123456789abc\LV_Rama_123456789abc.lir"
    let tab = Tab path
    let app = Application tab
    let dirs = { Work = dir.File "WorkDir"; Data = dir.File "Data"; Text = dir.File "Text" }

    let ctx =
        {
            App = app
            Install = { ProgId = "test"; Exe = "test"; Version = "2024.2.3.0"; Paths = dirs }
            Owner = { Pid = 1; Started = "42"; Window = 10L }
            Mode = Live
            Root = dir.Path
            Scratch = dir.Path
            Timeout = TimeSpan.FromSeconds 2.
            Notes = ResizeArray()
        }

    do
        for d in [ parent path; dirs.Work; dirs.Data; dirs.Text ] do
            ensureDir d

        for f in [ source; path ] do
            File.WriteAllText(f, "original")

    let work =
        {
            File = { Path = path; Hash = hash path }
            Source = { Path = source; Hash = hash source }
            Doc = tab
            Cache = Cache units
            Reused = true
        }

    member _.Tab = tab
    member _.App = app
    member _.Ctx = ctx
    member _.Work = work
    member _.Save() = Live.saveState ctx work None |> ignore
    member _.File name = dir.File name

    interface IDisposable with
        member _.Dispose() =
            try
                equal "original" (File.ReadAllText source)
            finally
                (dir :> IDisposable).Dispose()

[<Fact>]
let ``Попадание в кеш не разрешает сохранить ручную правку`` () =
    use f = new Fixture()
    f.Tab.Dirty <- true
    refused "Вкладка изменилась" (fun () -> Live.completeRead f.Ctx f.Work 0)
    equal (0, true) (f.Tab.Saves, f.Tab.Dirty)

[<Fact>]
let ``Временная таблица требует сохранения только технической копии`` () =
    use f = new Fixture()

    f.Tab.Read <-
        fun _ ->
            f.Tab.Dirty <- true
            [||]

    f.Work.Cache.Snapshot f.Ctx f.Work.Doc [ 2 ] TableRequest.Required |> ignore
    Live.completeRead f.Ctx f.Work 0 |> ignore
    equal (1, false) (f.Tab.Saves, f.Tab.Dirty)

[<Fact>]
let ``После переключения на исходную вкладку запись запрещена`` () =
    use f = new Fixture()

    f.Tab.Read <-
        fun _ ->
            f.Tab.Dirty <- true
            [||]

    f.Work.Cache.Snapshot f.Ctx f.Work.Doc [ 2 ] TableRequest.Required |> ignore
    f.App.Active <- Tab f.Work.Source.Path
    refused "Активная рабочая копия сменилась" (fun () -> Live.completeRead f.Ctx f.Work 0)
    equal (0, true) (f.Tab.Saves, f.Tab.Dirty)

[<Fact>]
let ``Сохранение на диске во время расчёта не заменяет привязку к прежней версии`` () =
    use f = new Fixture()
    f.Save()
    let info = f.Work.File.Path + ".live.json"
    let previous = hash info

    f.App.OnSolve <-
        fun () ->
            File.WriteAllText(f.Work.File.Path, "manual")
            Finished 0

    let options =
        {
            File = f.File "Output.lir"
            Results = f.File "results"
            Plan = None
            Rsn = false
            Rsu = false
            Snapshot = false
            Reactions = false
            Report = false
            Archive = false
        }

    refused "Вкладка изменилась" (fun () -> Solve.solve f.Ctx f.Work.Source.Path false options)
    equal previous (hash info)
    equal "manual" (File.ReadAllText f.Work.File.Path)

[<Fact>]
let ``После ошибки принудительного обновления координаты не возвращаются из старого кеша`` () =
    use f = new Fixture()
    f.Work.Cache.Set (InputTable 2) (J.parse "[[1,0,0,0],[2,4,0,0]]")
    f.Save()
    let first = Models.inspect f.Ctx f.Work.Source.Path false [ 2 ] true
    equal Null (J.get "nodes" first["tables"])
    Assert.Contains("Таблица 2 недоступна", f.Ctx.Notes[0])
    let next = Live.attach f.Ctx f.Work.Source.Path (ViewRequest.Work false)
    refused "Нет таблицы" (fun () -> next.Cache.Snapshot f.Ctx next.Doc [ 2 ] TableRequest.Required)

[<Fact>]
let ``Изменение КЭ 10 на плиту и назначение шарнира в одном патче отклоняется до записи`` () =
    use f = new Fixture()

    for n, rows in
        [
            2, "[[1,0,0,0],[2,4,0,0],[3,0,4,0],[4,4,4,0]]"
            3, "[[1,10,\"1,2\"]]"
            4, "[]"
            9, "[[1,0,null,null,\"S0\",null,null,null,null]]"
            10, "[[1,1]]"
            15, "[]"
        ] do
        f.Work.Cache.Set (InputTable n) (J.parse rows)

    f.Save()

    let patch =
        J.parse """{"elements":[[1,11,"1,2,3,4"]],"hinges":[[1,["MY"],[]]]}"""
        |> Model.validate false

    refused "hinges отсутствует КЭ 10 с номером 1" (fun () ->
        Models.change f.Ctx f.Work.Source.Path false (f.File "out.lir") patch)

    equal 0 f.Tab.Saves

let private prepareSync (f: Fixture) =
    let model = J.read (Hinged.fixture </> "model.json")
    let plan = J.read (Hinged.fixture </> "plan.json") |> Plans.validate
    let dcl = Dcl.fill plan (Array.init (plan.Cases.Length + 1) (fun _ -> Array.create 8 Cell.Empty))
    let previous = Array.copy (J.array "nodes" model)
    previous[2] <- J.parse "[3,1.5,0,3]"
    f.Work.Cache.Set (InputTable 2) (Arr previous)
    f.Save()

    f.Tab.Read <-
        function
        | InputTable 24 -> dcl
        | key -> J.toRows model[Tables.key key]

    let text = f.Ctx.Install.Paths.Text </> (f.Work.Doc.Title + ".txt")
    f.App.OnExport <- fun () -> File.Copy(Hinged.fixture </> "input.txt", text)
    text

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``После ручного перемещения узла 3 sync создаёт версию и продолжает работу в той же вкладке`` unsaved =
    use f = new Fixture()
    prepareSync f |> ignore
    // Координата X в предыдущем снимке 1,5 м, из текущей COM-таблицы приходит 2 м.
    let updated = "изменённый файл рамы"
    let path = f.Work.File.Path
    f.Tab.Dirty <- unsaved
    f.Tab.OnSave <- fun () -> File.WriteAllText(path, updated)

    if not unsaved then
        File.WriteAllText(path, updated)

    let result = Sync.capture f.Ctx path unsaved None None

    equal
        ("ok", true, unsaved, not unsaved)
        (J.str "status" result,
         J.boolean "published" result,
         J.boolean "includedUnsaved" result,
         J.boolean "savedChanges" result)

    let file = J.str "file" result
    let backup = J.str "backup" result
    equal updated (File.ReadAllText file)
    equal (if unsaved then "original" else updated) (File.ReadAllText backup)
    equal (path, file) (J.str "active" result["session"], J.str "source" result["session"])
    let changes = J.read (J.str "results" result </> "changes.json")
    let moved = changes["delta"] |> J.get "nodes" |> J.array "changed" |> Array.exactlyOne
    equal (Int 3, J.parse "[3,1.5,0,3]", J.parse "[3,2,0,3]") (moved["id"], moved["before"], moved["after"])
    let attached = Live.attach f.Ctx file (ViewRequest.Work false)
    equal (true, path, 1, false) (attached.Reused, attached.File.Path, f.Tab.Saves, f.Tab.Dirty)
    refused "Другая версия" (fun () -> Live.attach f.Ctx f.Work.Source.Path (ViewRequest.Work false))

[<Theory>]
[<InlineData("text", "Исходные данные изменились между чтениями")>]
[<InlineData("rsn", "Изменились сочетания РСН")>]
let ``Правка в середине sync оставляет ручные изменения несохранёнными и не публикует копию`` field reason =
    use f = new Fixture()
    let text = prepareSync f
    f.Tab.Dirty <- true
    let next = f.File "new.lir"

    if field = "text" then
        let export = f.App.OnExport

        f.App.OnExport <-
            fun () ->
                export ()

                f.App.OnExport <-
                    fun () ->
                        export ()
                        File.AppendAllText(text, " ")
    else
        let read = f.Tab.Read

        f.Tab.Read <-
            fun key ->
                let result = read key

                if key = InputTable 24 then
                    f.Tab.Read <-
                        fun key ->
                            let again = read key

                            if key = InputTable 24 then
                                again[1][8] <- Cell.Real 0.125

                            again

                result

    refused reason (fun () -> Sync.capture f.Ctx f.Work.File.Path true (Some next) None)
    equal (0, true, false) (f.Tab.Saves, f.Tab.Dirty, File.Exists next)
    equal "original" (File.ReadAllText f.Work.File.Path)

[<Theory>]
[<InlineData("rounded")>]
[<InlineData("wrong")>]
[<InlineData("blank")>]
[<InlineData("infinite")>]
let ``Проверка координат после Apply учитывает десятичную запятую и не подменяет пустое поле нулём`` scenario =
    let expected = [| [| Cell.Integer 1; Cell.Real 4.; Cell.Integer 0; Cell.Real 3. |] |]
    // 10⁻⁸ м — предел абсолютной погрешности сверки исходной таблицы координат.
    let x, y =
        match scenario with
        | "rounded" -> Cell.Text "4,000000005", Cell.Real 0.
        | "wrong" -> Cell.Real 4.00000002, Cell.Integer 0
        | "blank" -> Cell.Real 4., Cell.Empty
        | _ -> Cell.Real infinity, Cell.Integer 0

    let actual = [| [| Cell.Integer 1; x; y; Cell.Text "3,0" |] |]
    let verify () = Tables.assertRows (InputTable 2) expected actual

    match scenario with
    | "rounded" -> verify ()
    | "blank" -> refused "строка 1, столбец 3" verify
    | "infinite" -> refused "Неконечное число" verify
    | _ -> refused "строка 1, столбец 2" verify

[<Fact>]
let ``Нулевой шарнир отличается от отсутствующего даже при одинаковых остальных полях`` () =
    let row = Array.create 15 Cell.Empty
    row[0] <- Cell.Integer 1
    let hinge = Array.copy row
    hinge[5] <- Cell.Integer 0
    refused "строка 1, столбец 6" (fun () -> Tables.assertRows (InputTable 15) [| hinge |] [| row |])

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Ручные правки во время экспорта останавливают импорт устаревшей версии`` saved =
    use f = new Fixture()

    for n in Tables.standard 2 do
        f.Work.Cache.Set (InputTable n) J.empty

    f.Save()

    f.App.OnExport <-
        fun () ->
            File.WriteAllText(f.Ctx.Install.Paths.Text </> (f.Work.Doc.Title + ".txt"), "(0/33; M 1 CM 100 T 1 C 1/)")

            if saved then
                File.WriteAllText(f.Work.File.Path, "manual")
            else
                f.Tab.Dirty <- true

    let plan = example "loads.json" |> Plans.validate
    refused "Вкладка изменилась" (fun () -> LoadExchange.revise f.Ctx f.Work.Source.Path false (f.File "out.lir") plan)
    equal (0, 0) (f.Tab.Saves, f.App.Imports)

    if saved then
        equal "manual" (File.ReadAllText f.Work.File.Path)
    else
        Assert.True f.Tab.Dirty

[<Fact>]
let ``Обычная синхронизация не сохраняет несогласованную правку`` () =
    use f = new Fixture()
    f.Save()
    f.Tab.Dirty <- true
    refused "несохранённые изменения" (fun () -> Sync.capture f.Ctx f.Work.File.Path false None None)
    equal (0, true) (f.Tab.Saves, f.Tab.Dirty)

[<Fact>]
let ``Тот же PID после перезапуска не даёт прав на рабочую копию`` () =
    use f = new Fixture()
    f.Save()
    let ctx = { f.Ctx with Owner = { f.Ctx.Owner with Started = "43" } }
    refused "Активна другая схема" (fun () -> Live.attach ctx f.Work.Source.Path (ViewRequest.Work false))
    equal 0 f.Tab.Saves

[<Fact>]
let ``Исходник, изменённый на диске, не подменяет источник рабочей вкладки`` () =
    use f = new Fixture()
    f.Save()
    File.WriteAllText(f.Work.Source.Path, "other")

    try
        refused "исходник изменился" (fun () -> Live.attach f.Ctx f.Work.Source.Path (ViewRequest.Work false))
        equal "original" (File.ReadAllText f.Work.File.Path)
    finally
        File.WriteAllText(f.Work.Source.Path, "original")

[<Theory>]
[<InlineData("timeout")>]
[<InlineData("stopped")>]
let ``При остановке решателя сохраняются сведения о вкладке и не публикуется новый результат`` status =
    use f = new Fixture()
    f.Save()
    f.App.OnSolve <- fun () -> if status = "timeout" then TimedOut else Stopped 1

    let opts =
        {
            File = f.File "Run.lir"
            Results = f.File "results"
            Plan = None
            Rsn = false
            Rsu = false
            Snapshot = false
            Reactions = false
            Report = false
            Archive = false
        }

    let result = Solve.solve f.Ctx f.Work.Source.Path false opts
    equal status (J.str "status" result)
    equal f.Work.Source.Path (J.str "source" result["session"])
    equal f.Work.File.Path (J.str "active" result["session"])
    Assert.False(J.has "result" result["session"])

[<Theory>]
[<InlineData("working", "edit", "Файл рабочей копии изменился")>]
[<InlineData("source", "edit", "Сохранённая версия изменилась")>]
[<InlineData("working", "solve", "Файл рабочей копии изменился")>]
[<InlineData("source", "solve", "Сохранённая версия изменилась")>]
let ``Сохранение на диске во время чтения незакешированных таблиц блокирует первую запись и настройку CSV``
    changed
    command
    reason
    =
    use f = new Fixture()
    f.Save()

    let path =
        if changed = "working" then
            f.Work.File.Path
        else
            f.Work.Source.Path

    let tables = example "frame.json"

    f.Tab.Read <-
        fun (InputTable n as key) ->
            if n = 10 then
                File.WriteAllText(path, "manual")

            if n = 24 then
                [| Array.create 8 Cell.Empty |]
            else
                J.fallback (Tables.key key) J.empty tables |> J.toRows

    let output = f.File "new.lir"

    let opts =
        {
            File = output
            Results = f.File "results"
            Plan = None
            Rsn = false
            Rsu = false
            Snapshot = true
            Reactions = false
            Report = false
            Archive = false
        }

    let patch = example "span6.json" |> Model.validate false

    try
        refused reason (fun () ->
            if command = "edit" then
                Models.change f.Ctx f.Work.Source.Path false output patch
            else
                Solve.solve f.Ctx f.Work.Source.Path false opts)

        equal (0, 0, "manual") (f.Tab.Saves, f.Tab.CsvWrites, File.ReadAllText path)
        Assert.False(File.Exists output)
    finally
        if changed = "source" then
            File.WriteAllText(path, "original")

[<Fact>]
let ``Смена версии после Apply первой таблицы блокирует вторую правку и публикацию`` () =
    use f = new Fixture()
    let data = example "frame.json"

    for n in [ 2; 3; 4; 10 ] do
        let key = InputTable n
        f.Work.Cache.Set key data[Tables.key key]

    f.Save()
    let writes = ResizeArray<InputTable>()

    f.Tab.Replace <-
        fun t rows ->
            writes.Add t
            File.WriteAllText(f.Work.File.Path, "manual")
            rows

    let patch =
        J.parse """{"nodes":[[3,2.1,0,3]],"restraints":[[5,1,null,1,null,null,null,null]]}"""
        |> Model.validate false

    let output = f.File "new.lir"
    refused "Файл рабочей копии изменился" (fun () -> Models.change f.Ctx f.Work.Source.Path false output patch)
    equal ([ InputTable 2 ], 0) (List.ofSeq writes, f.Tab.Saves)
    Assert.False(File.Exists output)

[<Theory>]
[<InlineData("declined", "failed")>]
[<InlineData("error", "failed")>]
[<InlineData("missing", "incomplete")>]
let ``После неудачного расчёта ответ не содержит файл от прошлого успешного запуска`` outcome expected =
    use f = new Fixture()
    let old = f.File "Old.lir"
    File.WriteAllText(old, "old results")
    Live.saveState f.Ctx f.Work (Some old) |> ignore

    f.App.OnSolve <-
        fun () ->
            match outcome with
            | "declined" -> Declined
            | "error" -> Finished 1
            | _ -> Finished 0

    let opts =
        {
            File = f.File "Run.lir"
            Results = f.File "results"
            Plan = None
            Rsn = false
            Rsu = false
            Snapshot = false
            Reactions = false
            Report = false
            Archive = false
        }

    let result = Solve.solve f.Ctx f.Work.Source.Path false opts
    equal (expected, opts.File) (J.str "status" result, J.str "file" result)
    Assert.False(J.has "result" result["session"], "Ответ указывает на старый расчёт.")
    equal "old results" (File.ReadAllText old)
    let display = Live.attach f.Ctx old ViewRequest.FocusActive
    equal f.Work.File display.File

[<Theory>]
[<InlineData("changed", "Состав таблиц изменился извне")>]
[<InlineData("cleanup", "Не удалена временная таблица")>]
[<InlineData("switch", "Активная рабочая копия сменилась")>]
let ``Конфликт при чтении первой необязательной таблицы блокирует остальные чтения и сохранение вкладки`` event reason =
    use f = new Fixture()
    f.Save()
    let reads = ResizeArray<InputTable>()

    f.Tab.Read <-
        fun key ->
            reads.Add key
            f.Tab.Dirty <- true

            match event with
            | "changed" -> reject "Состав таблиц изменился извне. Операция прервана."
            | "cleanup" -> reject "Не удалена временная таблица."
            | _ ->
                f.App.Active <- Tab f.Work.Source.Path
                [||]

    refused reason (fun () -> Models.inspect f.Ctx f.Work.Source.Path false [ 2; 3; 4 ] false)
    equal ([ InputTable 2 ], 0, true) (List.ofSeq reads, f.Tab.Saves, f.Tab.Dirty)

[<Theory>]
[<InlineData("edit")>]
[<InlineData("loads")>]
[<InlineData("create")>]
let ``Переход с метров на миллиметры при подключении к сеансу блокирует ввод геометрии и нагрузок`` command =
    use f = new Fixture()
    f.Save()
    // Сначала проверка до открытия документа видит метры, к моменту получения кеша единицы уже изменены.
    f.App.Measurements <-
        fun () ->
            f.App.Measurements <- fun () -> { units with Geometry = 2 }
            units

    f.Tab.Read <- fun _ -> failwith "Ввод не должен начинаться при другом масштабе"
    let output = f.File "new.lir"

    refused "метрах" (fun () ->
        match command with
        | "create" -> Models.change f.Ctx "" true output (example "frame.json" |> Model.validate true)
        | "edit" -> Models.change f.Ctx f.Work.Source.Path false output (example "span6.json" |> Model.validate false)
        | _ -> LoadExchange.revise f.Ctx f.Work.Source.Path false output (example "loads.json" |> Plans.validate))

    equal (0, 0, false) (f.App.Imports, f.Tab.Saves, File.Exists output)

[<Theory>]
[<InlineData("edit")>]
[<InlineData("loads")>]
[<InlineData("solve")>]
let ``Ручную правку до первого чтения нельзя принять за изменение от временной таблицы`` command =
    use f = new Fixture()
    f.Save()
    f.Tab.OnSystem <- fun () -> f.Tab.Dirty <- true
    let mutable reads = 0

    f.Tab.Read <-
        fun _ ->
            reads <- reads + 1
            reject "Начато чтение после ручной правки."

    let output = f.File "new.lir"

    refused "Вкладка изменилась" (fun () ->
        match command with
        | "edit" -> Models.change f.Ctx f.Work.Source.Path false output (example "span6.json" |> Model.validate false)
        | "loads" -> LoadExchange.revise f.Ctx f.Work.Source.Path false output (example "loads.json" |> Plans.validate)
        | _ ->
            let opts =
                {
                    File = output
                    Results = f.File "results"
                    Plan = None
                    Rsn = false
                    Rsu = false
                    Snapshot = true
                    Reactions = false
                    Report = false
                    Archive = false
                }

            Solve.solve f.Ctx f.Work.Source.Path false opts)

    equal (0, 0, true) (reads, f.Tab.Saves, f.Tab.Dirty)

[<Theory>]
[<InlineData("released")>]
[<InlineData("locked")>]
let ``После события завершения расчёта ожидается освобождение файла, постоянная блокировка не даёт ложного успеха``
    scenario
    =
    use f = new Fixture()
    f.Save()

    let opts =
        {
            File = f.File "Run.lir"
            Results = f.File "results"
            Plan = None
            Rsn = false
            Rsu = false
            Snapshot = false
            Reactions = false
            Report = false
            Archive = false
        }

    let ctx =
        if scenario = "locked" then
            { f.Ctx with Timeout = TimeSpan.FromMilliseconds 80. }
        else
            f.Ctx

    let mutable release = Threading.Tasks.Task.CompletedTask
    let mutable held = Stream.Null

    f.App.OnSolve <-
        fun () ->
            let work = f.Ctx.Install.Paths.Work
            File.WriteAllText(work </> "Run_01.Run", "Расчёт успешно завершён.")
            let result = work </> "Run.DOCS" </> "AUTORES"
            ensureDir result

            for file in [ "tbl01.5_1.full.csv"; "tbl02.6_1.full.csv" ] do
                File.Copy(Hinged.fixture </> file, result </> file)

            let stream = File.Open(opts.File, FileMode.Open, FileAccess.Write, FileShare.None)
            held <- stream

            if scenario = "released" then
                release <-
                    Threading.Tasks.Task.Run(fun () ->
                        Threading.Thread.Sleep 150
                        stream.WriteByte 42uy
                        stream.Dispose())

            Finished 0

    try
        let result = Solve.solve ctx f.Work.Source.Path false opts

        if scenario = "released" then
            equal "ok" (J.str "status" result)
            equal opts.File (J.str "result" result["session"])
            let record = Live.record ctx f.Work.File.Path |> Option.get
            equal (hash opts.File) (Option.get record.Result).Hash
        else
            equal "incomplete" (J.str "status" result)
            Assert.Contains("не освободила", J.str "message" result["analysis"])
            Assert.False(J.has "result" result["session"])
    finally
        release.GetAwaiter().GetResult()
        held.Dispose()

[<Fact>]
let ``Фокус без активной вкладки не открывает схему заново`` () =
    use f = new Fixture()
    f.App.HasDocuments <- false

    refused "Для показа нужна активная рабочая копия" (fun () ->
        Models.focus f.Ctx f.Work.Source.Path (Some 1) [||] [||] false)

[<Fact>]
let ``Результат разрешён как ссылка для показа, но не как исходная модель для редактирования`` () =
    use f = new Fixture()
    let path = f.File "result.lir"
    File.WriteAllText(path, "result")
    Live.saveState f.Ctx f.Work (Some path) |> ignore
    let display = Models.show f.Ctx path false
    equal f.Work.Source.Path (J.str "source" display)

    refused "Другая версия уже открыта" (fun () ->
        Models.change f.Ctx path false (f.File "out.lir") (example "span6.json" |> Model.validate false))

    equal 0 f.Tab.Saves
