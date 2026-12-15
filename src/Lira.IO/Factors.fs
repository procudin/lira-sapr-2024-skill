namespace Lira.IO

open System
open System.IO
open System.Text.RegularExpressions
open Lira
open Lira.IO.Files

module Factors =
    let private read folder (CsvTable kind) =
        let files = Directory.GetFiles(folder, $"*.{kind}_1.csv") |> Array.sort
        require (files.Length > 0) $"Нет сопутствующей таблицы коэффициентов {kind}."
        require (kind <> 48 || files.Length = 1) "Для сверки требуется одна таблица 48."
        // ЛИРА вкладывает копии таблицы 39 и к усилиям, и к перемещениям.
        let tables =
            files
            |> Array.map (fun path ->
                Csv.rows path
                |> Seq.map snd
                |> Seq.filter (fun row -> Regex.IsMatch(row[0], "^[0-9]+$"))
                |> Seq.toArray)

        require (tables |> Array.forall (fun t -> t.Length > 0)) $"Пуста таблица {kind}."
        require (tables |> Array.forall ((=) tables[0])) $"Несколько различных таблиц коэффициентов {kind}."
        tables[0]

    let private near raw x = close 1e-8 1e-6 (number raw) x

    let private rsu (plan: Plan) (rows: string array array) =
        require
            (rows.Length = plan.Cases.Length && plan.Rsu.Length = rows.Length)
            "Число строк таблицы 48 не соответствует плану."

        for i in 0 .. rows.Length - 1 do
            let r, c, setting = rows[i], plan.Cases[i], plan.Rsu[i]

            let kind =
                match setting.Kind with
                | Duration.P -> "Постоянная"
                | Duration.Pl
                | Duration.Pl1 -> "Длительная"
                | _ -> "Кратковременная"

            let signs = if setting.Sign then [ "+/-"; "±" ] else [ "+" ]

            require
                (r.Length >= 16
                 && Csv.id r[2] = i + 1
                 && same r[3] c.Name
                 && Csv.first r[4] = kind
                 && intText r[7] = setting.Group
                 && List.contains r[6] signs
                 && near r[9] setting.Gamma
                 && near r[10] setting.LongTerm
                 && Array.forall2 near r[11..15] setting.Factors)
                $"Не совпадают вид или коэффициенты РСУ в таблице 48 для загружения {i + 1}."

    let private rsn (plan: Plan) (rows: string array array) =
        let mutable columns = [||]
        let mutable columnCount = 0
        let mutable cases = 0

        let finishBlock () =
            require (Array.isEmpty columns || cases = plan.Cases.Length) "Не совпадает размер блоков РСН в таблице 39."
            columns <- [||]
            cases <- 0

        for row in rows do
            require (row.Length >= 2) "Оборванная строка в таблице 39."

            if row[1] = "-R" then
                finishBlock ()
            else
                require (row.Length >= 5) "Оборванная строка в таблице 39."
                let cells = row[4..] |> Array.filter ((<>) "")

                if row[2].StartsWith("N ", StringComparison.Ordinal) then
                    finishBlock ()
                    columns <- Array.map Csv.id cells

                    require
                        (columns.Length > 0
                         && columnCount + columns.Length <= plan.Rsn.Length
                         && columns = [| columnCount + 1 .. columnCount + columns.Length |])
                        "Не совпадают номера блоков РСН в таблице 39."

                    columnCount <- columnCount + columns.Length
                else
                    require (columns.Length > 0) "Входная таблица РСН содержит строку вне блока."

                    require
                        (cases < plan.Cases.Length
                         && Csv.id row[2] = cases + 1
                         && cells.Length = columns.Length
                         && row[4 .. 3 + cells.Length] = cells)
                        $"Изменилась строка РСН для загружения {cases + 1}."

                    if plan.Rsu.Length > 0 then
                        let kind = (row[3].Split('(') |> Array.last).Trim(' ', ')')
                        require (kind = string plan.Rsu[cases].Kind) $"Изменён вид загружения {cases + 1} в таблице 39."

                    for i in 0 .. columns.Length - 1 do
                        let col = columns[i]

                        require
                            (near cells[i] plan.Rsn[col - 1].Factors[cases])
                            $"Изменился коэффициент РСН {col} для загружения {cases + 1}."

                    cases <- cases + 1

        finishBlock ()
        require (columnCount = plan.Rsn.Length) "Не совпадают размер или номера блоков РСН в таблице 39."

    let check folder (plan: Plan) =
        [
            if plan.Rsu.Length > 0 then
                read folder (CsvTable 48) |> rsu plan
                "rsu_inputs_checked", Int plan.Rsu.Length
            if plan.Rsn.Length > 0 then
                read folder (CsvTable 39) |> rsn plan
                "rsn_factors_checked", Int(plan.Cases.Length * plan.Rsn.Length)
        ]
