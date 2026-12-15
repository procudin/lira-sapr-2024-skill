module Lira.Tests.SolverFiles

open System.IO
open System.IO.Compression
open Xunit
open Lira
open Lira.IO

let private collect (dir: Folder) cases files =
    let source = dir.File @"Rama.DOCS\AUTORES"
    let output = dir.File "results"
    Files.ensureDir source
    Files.ensureDir output
    File.WriteAllText(dir.File "Rama_01.Rama", "Расчёт успешно завершён.")

    for name, rows in files do
        File.WriteAllLines(Path.Combine(source, name), (rows: string array))

    Artifacts.collect dir.Path "Rama" output cases
    |> Artifacts.summarize cases { Stages = [| 0; 1; 4 |]; End = Finished 0 }

let private table name = File.ReadAllLines(Path.Combine(Hinged.fixture, name))

[<Theory>]
[<InlineData("tbl01.5_1.full.csv", 5)>]
[<InlineData("tbl02.6_1.full.csv", 6)>]
[<InlineData("tbl03.8_1.full.csv", 8)>]
[<InlineData("tbl04.23_1.full.csv", 23)>]
[<InlineData("tbl05.58_1.full.csv", 58)>]
let ``Протокол успеха не компенсирует обрыв строки таблицы после идентификаторов`` file code =
    let header = (table file)[0]
    let row = if code = 8 then "1;;0;1;" else "1;1;"
    let original = table file

    for rows in [ [| header |]; [| header; row |]; Array.append original [| row |] ] do
        use dir = new Folder()
        let result = collect dir [| CsvTable code |] [ file, rows ]
        equal ("incomplete", J.ints [ code ]) (J.str "status" result, result["missingCsvTypes"])

[<Theory>]
[<InlineData("")>]
[<InlineData("NaN")>]
[<InlineData("нет")>]
let ``Таблица с заголовком и пустыми или нечисловыми усилиями не подтверждает расчёт`` value =
    use dir = new Folder()
    let file = "tbl02.6_1.full.csv"
    let header = (table file)[0]
    let row = "1;1;1;10;0;1;1;" + String.replicate 10 (value + ";")
    let result = collect dir [| CsvTable 6 |] [ file, [| header; row |] ]
    equal ("incomplete", J.ints [ 6 ]) (J.str "status" result, result["missingCsvTypes"])
    let message = J.str "message" result
    Assert.Contains(file, message)
    Assert.Contains("строка 2", message)

[<Fact>]
let ``Реальные пять таблиц рамы с заголовками загружений и нулевыми компонентами подтверждают расчёт`` () =
    use dir = new Folder()

    let files =
        Directory.GetFiles(Hinged.fixture, "*.full.csv")
        |> Array.map (fun path -> Files.leaf path, File.ReadAllLines path)

    let result = collect dir (Artifacts.required true true) files

    equal
        ("ok", J.ints [ 5; 6; 8; 23; 58 ], J.empty)
        (J.str "status" result, result["csvTypes"], result["missingCsvTypes"])

[<Fact>]
let ``Силы в центре плиты и диапазон номеров загружений для РСУ являются полными строками`` () =
    use dir = new Folder()
    let forces = "Id;Code;ЗАГР;Тип ЭЛЕМ;СУПЭЛЕМ;ЭЛЕМ;УЗЕЛ;NX;NY;NZ;TXY;TXZ;MX;MY;MXY;QX;QY;RZ;"
    let envelope = "Id;Code;СУПЭЛЕМ;ЭЛЕМ;УЗЕЛ;КРТ;СТ;КС;Г;NX;NY;NZ;TXY;TXZ;MX;MY;MXY;QX;QY;RZ;ЗАГРУЖЕНИЯ;"

    let rows =
        [
            "tbl02.6_2.full.csv",
            [| forces; "1;1-S;1 - ВЕС ПЛИТЫ;"; "2;1;1;11;0;1; C;0;0;0;0;0;.25;.27;-3.01;1.22;1.18;0;" |]
            "tbl03.8_2.full.csv", [| envelope; "1;;0;1;C;1;2;0;A1;0;0;0;0;0;.46;.51;-6.11;2.38;2.31;0;1...4;" |]
        ]

    let result = collect dir [| CsvTable 6; CsvTable 8 |] rows
    equal ("ok", J.empty) (J.str "status" result, result["missingCsvTypes"])

[<Theory>]
[<InlineData("intact", "")>]
[<InlineData("index", "Нет служебного оглавления")>]
[<InlineData("missing", "Пропуск или повтор")>]
[<InlineData("repeated", "Пропуск или повтор")>]
[<InlineData("corrupted", "Не совпал файл внутри архива")>]
let ``Проверяется оглавление архива и ровно одна копия файла с исходным SHA256`` scenario reason =
    use dir = new Folder()
    let original = dir.File "a.lir"
    let path = dir.File "Rama.zip"
    File.WriteAllText(original, "source")

    let write () =
        use zip = ZipFile.Open(path, ZipArchiveMode.Create)

        if scenario <> "index" then
            zip.CreateEntry("0") |> ignore

        if scenario <> "missing" then
            zip.CreateEntryFromFile(original, "a.lir") |> ignore

            if scenario = "repeated" then
                zip.CreateEntryFromFile(original, "A.LIR") |> ignore

    write ()

    if scenario = "corrupted" then
        File.WriteAllText(original, "other")

    let verify () = Artifacts.verifyArchive path [ "a.lir", Files.hash original ]

    if scenario = "intact" then
        equal 2 (verify ())
    else
        refused reason verify

[<Theory>]
[<InlineData("utf8", false)>]
[<InlineData("cp1251", false)>]
[<InlineData("utf8", true)>]
[<InlineData("cp1251", true)>]
let ``Таблица ЛИРЫ сохраняет кириллицу, разделители и пустые столбцы с кавычками и без`` encoding quoted =
    use dir = new Folder()
    let path = dir.File "test.csv"

    let label, line =
        if quoted then
            "Снег; ось \"Б\"", "\"Снег; ось \"\"Б\"\"\""
        else
            "Снег", "Снег"

    let text = $"ID;CODE;Имя;N;\r\n1;;{line}; -1.02e-5 ;\n ; ; \n"

    let codec =
        if encoding = "cp1251" then
            System.Text.CodePagesEncodingProvider.Instance.GetEncoding(1251)
            |> nonNull "CP1251"
        else
            System.Text.Encoding.UTF8

    File.WriteAllText(path, text, codec)

    equal
        [|
            "test.csv, строка 1", [| "ID"; "CODE"; "Имя"; "N"; "" |]
            "test.csv, строка 2", [| "1"; ""; label; "-1.02e-5"; "" |]
        |]
        (Csv.rows path |> Seq.toArray)

[<Fact>]
let ``Незакрытые кавычки в CSV дают причину и номер строки`` () =
    use dir = new Folder()
    let path = dir.File "bad.csv"
    File.WriteAllText(path, "ID;CODE;Имя\n1;;\"Снег;\n")
    refused "bad.csv, строка 2. Нарушен формат CSV" (fun () -> Csv.rows path |> Array.ofSeq)

[<Theory>]
[<InlineData("+1")>]
[<InlineData("1.0")>]
[<InlineData("1 2")>]
[<InlineData("-1")>]
[<InlineData("")>]
[<InlineData("0")>]
let ``Целочисленный номер результата требует положительных десятичных цифр`` raw =
    refused "Недопустимый номер" (fun () -> Csv.id raw)
