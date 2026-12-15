module Lira.Tests.Catalog

open System
open System.IO
open System.Text
open Xunit
open Lira
open Lira.IO

[<Fact>]
let ``Модуль 29419,95 МПа и сечение 0,6 на 0,4 м переходят в тс на м² и сантиметры`` () =
    // 29 419 950 кН/м² при 9,80665 кН/тс дают ровно 3 000 000 тс/м².
    let data = J.array "catalog" (example "study-hinged.json") |> Array.head
    let row = Profiles.section "" false (SectionId 1) data |> J.asArray
    equal [| Int 1; Int 0; Str "#176d88"; Null |] row[..3]
    Assert.StartsWith("Ro:2.5 E:3e+006 B:60 H:40 ", J.asString row[4])
    Assert.Contains(" Mu:0.2 EF:-1 EIy:-1 EIz:-1 ", J.asString row[4])

[<Fact>]
let ``Толщина 18 см плиты и минимальный коэффициент Пуассона попадают в строку типа 36`` () =
    let spec = J.parse """{"thickness":0.18,"nu":0,"E_MPa":9.80665,"density":0}"""
    let row = Profiles.section "" true (SectionId 2) spec |> J.asArray
    equal [| Int 2; Int 36; Str "#ae5933"; Null |] row[..3]
    Assert.StartsWith("Ro:0 E:1000 V:0 H:18 ", J.asString row[4])

[<Theory>]
[<InlineData("color", "\"#ABCdef\"", "#rrggbb")>]
[<InlineData("E_MPa", "0", "E_MPa")>]
[<InlineData("nu", "0.5", "nu")>]
[<InlineData("density", "-0.1", "density")>]
[<InlineData("height", "0.000009", "height")>]
[<InlineData("width", "true", "width")>]
let ``Материал с неверным свойством отклоняется до построения схемы`` field text reason =
    let original = J.array "catalog" (example "study-hinged.json") |> Array.head
    let bad = original |> J.set field (J.parse text)
    refused reason (fun () -> Profiles.section "" false (SectionId 1) bad)

let private table names =
    let width = 24
    let data = Array.zeroCreate<byte>(60 + width * Array.length names)
    let put (index: int) (value: int) = BitConverter.GetBytes(value).CopyTo(data, index)
    Encoding.ASCII.GetBytes("LiraWin steel Sortament ver. 1.6").CopyTo(data, 0)
    put 34 names.Length
    put 38 width
    put 44 60
    put 52 data.Length

    for i, (name: string) in Array.indexed names do
        Encoding.ASCII.GetBytes(name).CopyTo(data, 60 + i * width)

    data

[<Theory>]
[<InlineData("square", "gnkv_2012.profiles.srt", 1018, "Tubing")>]
[<InlineData("rectangular", "gnpr_2012.profiles.srt", 1018, "Tubing")>]
[<InlineData("pipe", "truba2.profiles.srt", 1014, "Pipe")>]
let ``Сортамент сохраняет точное имя и порядок, фильтрует префикс и проверяет наличие профиля``
    family
    file
    kind
    section
    =
    use dir = new Folder()
    File.WriteAllBytes(dir.File file, table [| " 80 x 3,5 "; "90 x 5"; "80 x 3" |])
    let output = Profiles.list dir.Path family "80 "
    equal (file, 2, J.strings [ "80 x 3,5"; "80 x 3" ]) (J.str "file" output, J.int "count" output, output["names"])

    let make shape plate =
        let profile = Obj [ "shape", Str shape; "profile", Str family ]
        Profiles.section dir.Path plate (SectionId 1) profile |> J.asArray

    let row = make "80 x 3" false
    equal (Int kind) row[1]
    Assert.Contains($" Section = {section}  MatId = STL  File  = |{file}|  Shape = |80 x 3| ", J.asString row[4])
    refused "не найден" (fun () -> make "80 x 3.5" false)
    refused "для стержней" (fun () -> make "80 x 3" true)

[<Theory>]
[<InlineData("header", "формат сортамента")>]
[<InlineData("range", "границы списка")>]
[<InlineData("count", "границы списка")>]
[<InlineData("duplicate", "повторяющиеся имена")>]
[<InlineData("escape", "повторяющиеся имена")>]
let ``Повреждённые границы и посторонние символы в сортаменте не попадают в таблицу 9`` defect reason =
    use dir = new Folder()

    let second =
        match defect with
        | "duplicate" -> "80 x 3"
        | "escape" -> "90|1"
        | _ -> "90 x 3"

    let bytes = table [| "80 x 3"; second |]

    match defect with
    | "header" -> bytes[0] <- 0uy
    | "range" -> bytes[52] <- bytes[52] - 1uy
    | "count" -> bytes[37] <- 255uy
    | _ -> ()

    File.WriteAllBytes(dir.File "gnkv_2012.profiles.srt", bytes)
    refused reason (fun () -> Profiles.names dir.Path "square")

[<Fact>]
let ``Путь вне трёх известных семейств недоступен даже при существующем файле`` () =
    use dir = new Folder()
    File.WriteAllBytes(dir.File "other.srt", table [| "80 x 3" |])
    refused "Выберите семейство" (fun () -> Profiles.names dir.Path "other.srt")
