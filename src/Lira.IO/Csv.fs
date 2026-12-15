namespace Lira.IO

open System
open System.IO
open System.Text
open System.Text.RegularExpressions
open Microsoft.VisualBasic.FileIO
open Lira
open Lira.IO.Files

type CsvRow =
    {
        Where: string
        Fields: string array
        Header: Map<string, int>
        Heading: bool
    }

    member r.Item
        with get key =
            match r.Header.TryFind key with
            | Some i when i < r.Fields.Length -> r.Fields[i]
            | _ -> reject $"{r.Where}. Нет столбца {key}."

    member r.Third =
        if r.Fields.Length < 3 then
            reject $"{r.Where}. Нет третьего столбца."

        r.Fields[2]

module Csv =
    let text path =
        try
            File.ReadAllText(path, UTF8Encoding(false, true))
        with :? DecoderFallbackException ->
            File.ReadAllText(path, CodePagesEncodingProvider.Instance.GetEncoding(1251) |> nonNull "Нет CP1251.")

    let private quotedRows name (input: TextReader) =
        seq {
            use parser = new TextFieldParser(input)
            parser.SetDelimiters(";")
            parser.HasFieldsEnclosedInQuotes <- true
            parser.TrimWhiteSpace <- true

            while not parser.EndOfData do
                let pos = parser.LineNumber

                let cells =
                    try
                        parser.ReadFields() |> nonNull "Оборванная строка CSV."
                    with :? MalformedLineException ->
                        reject $"{name}, строка {pos}. Нарушен формат CSV."

                yield pos, cells |> Array.map _.Trim()
        }

    let private plainRows (input: TextReader) =
        let next pos =
            match input.ReadLine() with
            | null -> None
            | line -> Some((pos, line.Split(';', StringSplitOptions.TrimEntries)), pos + 1L)

        Seq.unfold next 1L

    let rows path =
        seq {
            let name, body = leaf path, text path
            use input = new StringReader(body)
            // При наличии кавычек разделитель и перенос строки могут быть частью поля.
            let records =
                if body.Contains '"' then
                    quotedRows name input
                else
                    plainRows input

            for pos, cells in records do
                if cells |> Array.exists (String.IsNullOrWhiteSpace >> not) then
                    yield $"{name}, строка {pos}", cells
        }

    let matching folder (CsvTable code) family =
        let target = if family = PlateForce then 2 else 1
        let suffix = $".{code}_{target}.full.csv"
        let files = Directory.GetFiles(folder, "*" + suffix)
        require (files.Length <= 1) $"Ожидается одна таблица *{suffix}, найдено {files.Length}."
        suffix, Array.tryHead files

    let private readRows folder (CsvTable code as table) family required nonempty =
        let suffix, path = matching folder table family

        seq {
            match path with
            | None -> require (not required) $"Нет таблицы *{suffix}."
            | Some file ->
                use iter = (rows file).GetEnumerator()
                require (iter.MoveNext()) $"{leaf file} пуст."
                let titles = iter.Current |> snd |> Array.map _.ToUpperInvariant()
                let columns = titles |> Array.mapi (fun i name -> name, i) |> Array.filter (fst >> ((<>) ""))
                let header = Map.ofArray columns

                let keys =
                    [
                        "ID"
                        "CODE"
                        "СУПЭЛЕМ"
                        match family with
                        | Displacement ->
                            "УЗЕЛ"
                            "X"
                            "Z"
                        | PlateForce ->
                            "ЭЛЕМ"
                            "УЗЕЛ"
                            "MX"
                            "MY"
                        | BarForce ->
                            "ЭЛЕМ"
                            "N"
                            (if code = 8 then "НС" else "СЕЧ")
                        if code = 8 then
                            "ЗАГРУЖЕНИЯ"
                    ]

                require
                    (header.Count = columns.Length && List.forall header.ContainsKey keys)
                    $"{leaf file} — неверные заголовки таблицы."

                let mutable count = 0

                let width =
                    if Array.last titles = "" then
                        titles.Length - 1
                    else
                        titles.Length

                while iter.MoveNext() do
                    let where, r = iter.Current
                    let row = { Where = where; Fields = r; Header = header; Heading = false }

                    if Regex.IsMatch(row["CODE"], @"^\d+-[Ss]$") then
                        yield { row with Heading = true }
                    else
                        if r.Length < width then
                            reject $"{where}. Оборванная строка данных."

                        match row["СУПЭЛЕМ"] with
                        | "0"
                        | "" -> ()
                        | _ -> reject $"{where}. Суперэлементы требуют отдельной нумерации."

                        count <- count + 1
                        yield row

                require (not nonempty || count > 0) $"{leaf file} не содержит данных."
        }

    let read folder table family required = readRows folder table family required true
    let forces folder table = readRows folder table BarForce true false

    let integer minimum (raw: string) =
        match Int32.TryParse(raw, Globalization.NumberStyles.None, inv) with
        | true, n when n >= minimum && not (raw.Contains '\000') -> n
        | _ -> reject $"Недопустимый номер «{raw}»."

    let id = integer 1
    let first (s: string) = Regex.Match(s, @"^\s*(\S+)").Groups[1].Value

    let group (CsvTable kind) (r: CsvRow) =
        if kind = 5 || kind = 6 then
            id r["ЗАГР"]
        else
            first r.Third |> id

    let checkCaption (CsvTable code) (titles: string array) (row: CsvRow) =
        let label = row.Third
        let split = label.IndexOf(" - ", StringComparison.Ordinal)

        if split > 0 then
            let name = label.Substring(split + 3).Trim()

            if name <> "" then
                let i = first label |> id
                require (i <= titles.Length) $"В плане нет номера {i}."
                let kind = if code = 5 || code = 6 then "загружения" else "РСН"
                Snapshot.checkName kind i titles[i - 1] name

    let station (CsvTable kind) family (r: CsvRow) =
        require (r["СУПЭЛЕМ"] = "0") "Требуется нулевой номер суперэлемента."

        match family with
        | Displacement -> Station.Node(NodeId(id r["УЗЕЛ"]))
        | PlateForce ->
            require (kind = 8 || r["ТИП ЭЛЕМ"] = "11") "Нужны четырёхузловые элементы плиты КЭ 11."
            require (r["УЗЕЛ"] = "С" || r["УЗЕЛ"] = "C") "Ожидаются значения в центрах пластин."
            Station.Centre(ElementId(id r["ЭЛЕМ"]))
        | BarForce ->
            require
                (kind = 8 || (r["КОЭ/ТИП КЭ"].Split('/') |> Array.last).Trim() = "10")
                "Проверка поддерживает только рамы КЭ 10."

            Station.Cut(ElementId(id r["ЭЛЕМ"]), CutId(id (r[if kind = 8 then "НС" else "СЕЧ"])))

    let includedCases count (text: string) =
        let ids = ResizeArray<int>()

        for token in Regex.Split(text.Trim(), @"\s+") |> Array.filter ((<>) "") do
            let m = Regex.Match(token, @"^(-?)([0-9]+)(?:\.\.\.(-?)([0-9]+))?$")
            require m.Success $"Недопустимый номер РСУ {token}."
            let sign = if m.Groups[1].Value = "-" then -1 else 1
            let start = id m.Groups[2].Value
            let last = if m.Groups[4].Success then id m.Groups[4].Value else start

            require
                ((m.Groups[3].Value = "" || sign = -1) && start <= last && last <= count)
                $"Недопустимый диапазон загружений {token}."

            for i = start to last do
                ids.Add(i * sign)

            require (ids.Count <= count) "Проверьте номера загружений РСУ."

        require
            (ids.Count > 0 && (ids |> Seq.map abs |> Set.ofSeq).Count = ids.Count)
            "Проверьте номера загружений РСУ."

        ids.ToArray()

    let each folder table family validateTitle visit =
        for row in read folder table family true do
            validateTitle row

            if not row.Heading then
                try
                    let values = Components.fields family |> Array.map (fun key -> number row[key])
                    visit row (station table family row) values
                with Rejected msg ->
                    reject $"{row.Where}. {msg}"
