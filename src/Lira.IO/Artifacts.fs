namespace Lira.IO

open System
open System.IO
open System.IO.Compression
open System.Diagnostics
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Lira
open Lira.IO.Files

type AnalysisFiles =
    {
        Protocol: string option
        ProtocolOk: bool
        Tables: CsvTable array
        Issues: (CsvTable * string) array
        Files: string array
    }

module Artifacts =
    let empty = { Protocol = None; ProtocolOk = false; Tables = [||]; Issues = [||]; Files = [||] }

    /// В 2024 R2.3 событие окончания расчёта может опередить запись последнего блока .lir.
    /// Ждём два одинаковых снимка размера и времени записи с доступом на чтение без писателя.
    let awaitRelease (timeout: TimeSpan) path =
        let sample () =
            try
                use file = File.Open(path, FileMode.Open, FileAccess.Read, FileShare.Read)

                if file.Length = 0L then
                    None
                else
                    Some(file.Length, File.GetLastWriteTimeUtc path)
            with
            | :? FileNotFoundException -> None
            | :? IOException as ex when (ex.HResult &&& 0xFFFF) = 32 || (ex.HResult &&& 0xFFFF) = 33 -> None

        let elapsed = Stopwatch.StartNew()

        let rec wait previous =
            let current = sample ()

            if current.IsSome && current = previous then
                Ok()
            elif elapsed.Elapsed >= timeout then
                Error $"ЛИРА не освободила {leaf path} до конца ожидания. Проверьте файл расчёта."
            else
                Thread.Sleep 40
                wait current

        wait None

    let required rsu rsn =
        [|
            5
            6
            if rsu then
                8
            if rsn then
                23
                58
        |]
        |> Array.map CsvTable

    /// Даже без плана расчёт подтверждает таблица с числовыми строками.
    /// Строки 1-S и т.п. содержат только заголовок группы.
    let private validateRows kind path =
        let mutable location = leaf path

        try
            use iter = (Csv.rows path).GetEnumerator()
            require (iter.MoveNext()) "Пустая таблица."
            let header = snd iter.Current |> Array.map _.ToUpperInvariant()

            let width =
                if Array.last header = "" then
                    header.Length - 1
                else
                    header.Length

            require (width > 2 && header[0] = "ID" && header[1] = "CODE") "Нет заголовка таблицы."

            let components =
                if kind = 5 || kind = 23 then Components.displacements
                elif Array.contains "NX" header then Components.plates
                else Components.bars

            let numbers =
                header
                |> Array.indexed
                |> Array.choose (fun (i, name) -> if Array.contains name components then Some i else None)

            require (numbers.Length > 0) "Нет столбца с результатами."
            let mutable seen = false

            while iter.MoveNext() do
                let where, r = iter.Current
                location <- where
                require (r.Length >= 2) "Оборванная строка."
                Csv.id r[0] |> ignore

                if not (Regex.IsMatch(r[1], @"^\d+-[Ss]$")) then
                    require (r.Length >= width) "Неполная строка."

                    if r[1] <> "" then
                        Csv.id r[1] |> ignore

                    for i in numbers do
                        number r[i] |> ignore

                    seen <- true

            require seen "Нет числовых строк."
            Ok()
        with Rejected reason ->
            Error $"{location}. {reason}"

    let collect work name folder requested =
        let log = work </> (name + "_01." + name)

        let protocol, ok =
            if File.Exists log then
                let saved = folder </> "protocol.txt"
                File.Copy(log, saved, false)
                Some saved, Regex.IsMatch(File.ReadAllText saved, @"(?im)^\s*Расч[её]т успешно заверш[её]н[.!]?\s*$")
            else
                None, false

        let paths = ResizeArray<string>()
        let kinds = ResizeArray<CsvTable>()
        let issues = ResizeArray<CsvTable * string>()
        let source = work </> (name + ".DOCS") </> "AUTORES"
        let needs n = Array.contains (CsvTable n) requested

        if Directory.Exists source then
            for file in Directory.EnumerateFiles(source, "*.csv") |> Seq.sort do
                let target = folder </> leaf file

                let table =
                    Regex.Match(leaf file, @"\.(5|6|8|23|58)(?:_[1-9]\d*)?\.full\.csv$", RegexOptions.IgnoreCase)

                let extra = Regex.Match(leaf file, @"\.(39|48)_1\.csv$", RegexOptions.IgnoreCase)

                if table.Success then
                    let kind = intText table.Groups[1].Value

                    if needs kind then
                        match validateRows kind file with
                        | Ok() ->
                            File.Copy(file, target, false)
                            paths.Add target
                            kinds.Add(CsvTable kind)
                        | Error reason -> issues.Add(CsvTable kind, reason)
                elif extra.Success then
                    let kind = intText extra.Groups[1].Value

                    if (kind = 39 && needs 23) || (kind = 48 && needs 8) then
                        let encoding =
                            if kind = 48 then
                                CodePagesEncodingProvider.Instance.GetEncoding(1251) |> nonNull "Нет CP1251."
                            else
                                Encoding.UTF8

                        let text = File.ReadAllText(file, encoding).Replace("\000", "").Replace("\uFEFF", "")
                        use stream = File.Open(target, FileMode.CreateNew, FileAccess.Write, FileShare.None)
                        use writer = new StreamWriter(stream, UTF8Encoding(true))
                        writer.Write text
                        paths.Add target

        {
            Protocol = protocol
            ProtocolOk = ok
            Tables = kinds.ToArray() |> Array.distinct
            Issues = issues.ToArray()
            Files = paths.ToArray()
        }

    let summarize required run files =
        let missing = required |> Array.filter (fun t -> not (Array.contains t files.Tables))

        let gaps =
            [
                if not files.ProtocolOk then
                    "Протокол не подтверждает успех."
                if missing.Length > 0 then
                    let ids = missing |> Array.map (fun (CsvTable n) -> string n) |> String.concat ", "
                    $"Нет полных таблиц {ids}."

                    for table, reason in files.Issues do
                        if Array.contains table missing then
                            reason
                if Array.contains (CsvTable 8) required && not (Array.contains 1 run.Stages) then
                    "Нет подтверждения стадии РСУ."
                if Array.contains (CsvTable 23) required && not (Array.contains 4 run.Stages) then
                    "Нет подтверждения стадии РСН."
            ]

        let status, message =
            match run.End with
            | Declined -> "failed", "ЛИРА отклонила запуск. Проверьте PackageAnalysisLog.TXT."
            | TimedOut ->
                "timeout", "Время ожидания истекло. Расчёт может продолжаться. Не запускайте повторно до проверки."
            | Stopped _
            | Finished 2 -> "stopped", "Расчёт остановлен или приостановлен. Проверьте окно ЛИРЫ."
            | Finished 0 when gaps.IsEmpty -> "ok", "Расчёт завершён. Протокол и таблицы сохранены."
            | Finished 0 -> "incomplete", String.concat " " gaps
            | Finished code -> "failed", $"Ошибка расчёта, код {code}. Проверьте протокол."

        let tableNumbers items = J.list (fun (CsvTable n) -> Int n) items

        Obj
            [
                "status", Str status
                "message", Str message
                "stages", J.ints run.Stages
                "code",
                (match run.End with
                 | Finished code -> Int code
                 | _ -> Null)
                "stopCode",
                (match run.End with
                 | Stopped code -> Int code
                 | _ -> Null)
                "protocol", J.optional Str files.Protocol
                "protocolOk", Bool files.ProtocolOk
                "files", J.strings files.Files
                "csvTypes", tableNumbers files.Tables
                "requiredCsvTypes", tableNumbers required
                "missingCsvTypes", tableNumbers missing
            ]

    let verifyArchive path expected =
        use archive = ZipFile.OpenRead path
        require (not (isNull (archive.GetEntry "0"))) "Нет служебного оглавления архива ЛИРЫ."

        for name, digest in expected do
            let matches = archive.Entries |> Seq.filter (fun e -> same e.FullName name) |> Seq.toList

            match matches with
            | [ entry ] ->
                use stream = entry.Open()
                require (hashStream stream = digest) $"Не совпал файл внутри архива {name}."
            | _ -> reject $"Пропуск или повтор в архиве ЛИРЫ — {name}."

        archive.Entries.Count

    let archive (app: ISession) file folder files timeout =
        let name = stem file
        let target = folder </> (name + ".zip")
        let tmp = folder </> ("Packing_" + guid () + ".zip")
        fresh target
        fresh tmp

        let expected =
            [
                name + ".lir", hash file
                name + "_01." + name, hash (files.Protocol |> expect "Нет протокола.")
                for path in files.Files do
                    if path.EndsWith(".full.csv", StringComparison.OrdinalIgnoreCase) then
                        leaf path, hash path
            ]

        app.StartZip(file, tmp)
        let timer = Stopwatch.StartNew()
        let mutable count = None

        while count.IsNone && timer.Elapsed < timeout do
            Thread.Sleep 180

            if File.Exists tmp then
                try
                    (File.Open(tmp, FileMode.Open, FileAccess.Read, FileShare.None)).Dispose()
                    count <- Some(verifyArchive tmp expected)
                with
                | :? IOException
                | :? InvalidDataException -> ()

        let entries =
            count
            |> expect $"Истекло время ожидания архива. Проверьте незавершённый файл {tmp}."

        File.Move(tmp, target, false)
        Obj [ "file", Str target; "entries", Int entries; "sha256", Str(hash target); "verified", Bool true ]
