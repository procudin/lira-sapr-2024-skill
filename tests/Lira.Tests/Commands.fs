module Lira.Tests.Commands

open System.IO
open Xunit
open Lira
open Lira.Cli
open Lira.IO

[<Theory>]
[<InlineData("inspect")>]
[<InlineData("open")>]
[<InlineData("sync")>]
[<InlineData("focus")>]
[<InlineData("loads")>]
[<InlineData("read-loads")>]
[<InlineData("solve")>]
[<InlineData("edit")>]
let ``Отсутствующая исходная схема отклоняется до запуска ЛИРЫ`` action =
    use dir = new Folder()
    let o = Options.Parse [| action; "-Path"; dir.File "missing.lir" |]
    refused "Нужен файл .lir" (fun () -> o.Check [ "path" ])

[<Theory>]
[<InlineData("Quiet")>]
[<InlineData("Shared")>]
let ``Принудительное перечитывание кеша относится только к видимой вкладке`` mode =
    let o = Options.Parse [| "inspect"; "-UiMode"; mode; "-Refresh" |]
    refused "только в Live" (fun () -> o.Check [ "uimode"; "refresh" ])

[<Theory>]
[<InlineData("focus")>]
[<InlineData("sync")>]
let ``Показ и синхронизация не запускают ЛИРУ при отсутствии рабочей вкладки`` action =
    let o = Options.Parse [| action |]
    refused "уже открытая рабочая вкладка" (fun () -> o.CheckSession false)

[<Fact>]
let ``Пустое выделение и неизвестный номер таблицы отклоняются до подключения`` () =
    let o = Options.Parse [| "focus" |]
    refused "Выберите загружение" (fun () -> o.Check [])
    let query = Options.Parse [| "inspect"; "-TableIds"; "2,3,33" |]
    refused "номера таблиц" (fun () -> query.Check [ "tableids" ])

[<Fact>]
let ``Неправильное имя файла и попытка передать путь каталога вместо модели не попадают в COM`` () =
    use dir = new Folder()
    let file = dir.File "fake.txt"
    File.WriteAllText(file, "not a model")

    for path in [ file; dir.Path ] do
        let o = Options.Parse [| "open"; "-Path"; path |]
        refused "Нужен файл .lir" (fun () -> o.Check [ "path" ])

[<Fact>]
let ``Опечатка в имени ключа не включает опцию подхвата несохранённых правок`` () =
    refused "имя параметра" (fun () -> Options.Parse [| "sync"; "--include---unsaved" |])

[<Fact>]
let ``Пользователь видит версию скилла и поддержку COM до подключения к ЛИРЕ`` () =
    use dir = new Folder()
    let code, report = cli dir [ "help" ]
    equal 0 code

    let expected = typeof<Options>.Assembly.GetName().Version |> nonNull "Нет номера сборки."

    equal (expected.ToString 3) (J.str "skillVersion" report)
    equal true (J.boolean "builtInComEnabled" report)

[<Fact>]
let ``Справка показывает доступные команды, варианты записи аргументов и коды возврата без COM`` () =
    use dir = new Folder()
    let code, report = cli dir [ "help" ]
    equal 0 code
    let names = J.keys report["commands"]

    for action in
        [
            "create"
            "edit"
            "validate"
            "validate-loads"
            "inspect"
            "study"
            "profiles"
            "grid"
            "slab"
            "audit"
            "read-loads"
            "loads"
            "check"
            "export-plan"
            "reactions"
            "report"
            "solve"
            "sync"
            "open"
            "focus"
            "status"
        ] do
        Assert.Contains(action, names)

    equal (Str "review") (J.get "2" report["exitCodes"])
    Assert.Contains("--out-file", J.str "arguments" report)
