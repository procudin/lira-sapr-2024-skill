module Lira.Tests.Isolation

open System
open System.IO
open Xunit
open Lira
open Lira.Cli
open Lira.Com
open Lira.IO

[<Fact>]
let ``По умолчанию видимая работа, изоляция запускается только по явной опции`` () =
    let parse (args: string array) = Options.Parse args
    let visible = parse [| "inspect"; "-Path"; "Рама.lir" |]
    equal (Live, false) (visible.Mode, Quiet.requested visible)

    equal
        true
        (parse [| "inspect"; "--ui-mode"; "Quiet"; "-Path"; "Рама.lir" |]
         |> Quiet.requested)

    equal false (parse [| "study"; "-UiMode"; "Quiet"; "-DryRun" |] |> Quiet.requested)
    equal false (parse [| "status"; "-UiMode"; "Quiet" |] |> Quiet.requested)
    equal false (parse [| "solve"; "-UiMode"; "Shared" |] |> Quiet.requested)

[<Theory>]
[<InlineData(0L)>]
[<InlineData(123456L)>]
let ``Даже у фонового сеанса без видимого окна есть владелец, второй запуск запрещён`` window =
    let owner = { Pid = 4242; Started = "2024"; Window = window }
    refused "уже запущена" (fun () -> Desktop.requireFree [| owner |])

[<Fact>]
let ``Путь или произвольное имя не может использоваться как идентификатор фоновой задачи`` () =
    for name in [ "..\\study"; "Default"; "LiraJob_.."; "LiraJob_0123456789abcdef0123456789abcdef\n" ] do
        refused "внутреннее имя" (fun () -> Desktop.verifyName name)

[<Fact>]
let ``Подстановка внутреннего аргумента в обычный запуск не даёт доступа к рабочему сеансу`` () =
    let name = "LiraJob_" + Guid.NewGuid().ToString("N")

    refused "рабочий стол не подтверждён" (fun () ->
        Quiet.worker name "" (fun _ -> failwith "Неожиданное открытие сеанса"))

[<Fact>]
let ``Параметры запроса не должны незаметно менять область действия команды`` () =
    for args, reason in
        [
            [| "edit"; "-Spec"; "a"; "--spec"; "b" |], "повторный"
            [| "inspect"; "--new-view"; "false" |], "не принимает значений"
            [| "focus"; "-Path"; "one"; "two" |], "Лишние значения"
            [| "solve"; "-ResultsDir"; " " |], "Нет значения"
        ] do
        refused reason (fun () -> Options.Parse args)

    let o = Options.Parse [| "solve"; "-UiMode"; "Quiet"; "-NewView" |]
    refused "только в режиме Live" (fun () -> o.NewView)
    refused "неприменим" (fun () -> o.Check [ "uimode" ])

[<Theory>]
[<InlineData("timeout")>]
[<InlineData("stopped")>]
let ``Отказ закрывать занятый сеанс сохраняет результат остановленного расчёта и пояснение с номером процесса`` status =
    let result, warning =
        Desktop.executeOwned (fun () -> status) (fun () -> reject "Открыт документ. Процесс 123.")

    equal (status, Some "Открыт документ. Процесс 123.") (result, warning)

[<Fact>]
let ``Исключение при выходе из занятого сеанса дополняет первичную причину сбоя COM`` () =
    let ex =
        Assert.Throws<Rejected>(fun () ->
            Desktop.executeOwned (fun () -> reject "Обрыв COM") (fun () -> reject "Остался процесс 123.")
            |> ignore)

    Assert.Contains("Обрыв COM", errorText ex)
    Assert.Contains("Остался процесс 123.", errorText ex)

[<Fact>]
let ``Безопасное завершение вызывается также после отказа команды`` () =
    let mutable closed = 0

    refused "Повреждён файл" (fun () ->
        Desktop.executeOwned (fun () -> reject "Повреждён файл") (fun () -> closed <- closed + 1))

    equal 1 closed

[<Fact>]
let ``Ожидание более Int32 MaxValue миллисекунд отклоняется до запуска решателя`` () =
    let check seconds = (Options.Parse [| "solve"; "-TimeoutSec"; seconds |]).Timeout
    equal (TimeSpan.FromSeconds 2147483.) (check "2147483")
    refused "2147483" (fun () -> check "2147484")

[<Theory>]
[<InlineData("timeout", true, "timeout")>]
[<InlineData("stopped", true, "stopped")>]
[<InlineData("ok", true, "incomplete")>]
[<InlineData("ok", false, "ok")>]
let ``Родитель Quiet проверяет фактический выход процесса и сохраняет первичную диагностику расчёта``
    stage
    running
    expected
    =
    let session = Obj [ "mode", Str "Quiet"; "process", Int 123; "closed", Bool false ]
    let analysis = Obj [ "message", Str "Результат анализа" ]

    let reply =
        Quiet.outcome running "request.json" (Obj [ "session", session; "status", Str stage; "analysis", analysis ])

    equal
        (expected, not running, analysis)
        (J.str "status" reply, J.boolean "closed" reply["session"], reply["analysis"])

    if running then
        Assert.Contains("123", J.str "error" reply)
        equal "request.json" (J.str "job" reply)
    else
        Assert.False(J.has "job" reply)
