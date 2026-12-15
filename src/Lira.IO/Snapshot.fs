namespace Lira.IO

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open Lira
open Lira.IO.Files

/// Общие проверки происхождения файлов, в том числе старых выгрузок без SHA-256.
/// sha256 идентифицирует модель .lir, а modelSha256 и readbackSha256 относятся к JSON.
module Snapshot =
    let hashes model raw modelHash inputHash =
        let values = HashSet<string>(StringComparer.OrdinalIgnoreCase)
        let hasHash d = J.has "sha256" d || J.has "sourceSha256" d

        for data in [ model; raw ] do
            for key in [ "sha256"; "sourceSha256" ] do
                if J.has key data then
                    let value = J.str key data
                    require (Regex.IsMatch(value, @"\A[a-fA-F0-9]{64}\z")) "Неверная запись SHA-256."
                    values.Add value |> ignore

        require (values.Count <= 1) "Разные SHA-256 исходных моделей."

        if J.has "readbackSha256" model then
            require (same (J.str "readbackSha256" model) (inputHash ())) "Прочитан другой файл readback.json."

        if J.has "modelSha256" raw then
            require (same (J.str "modelSha256" raw) (modelHash ())) "Прочитан другой файл model.json."

        J.has "readbackSha256" model
        || J.has "modelSha256" raw
        || (hasHash model && hasHash raw)

    let confirm folder model raw =
        let digest file () = hash (folder </> file)
        hashes model raw (digest "model.json") (digest "readback.json") |> ignore

    // Только источники. Отчёт и результаты проверок могут пересоздаваться без изменения отпечатка.
    let private inputs folder =
        let included (name: string) =
            name.EndsWith(".csv", StringComparison.Ordinal)
            || List.contains name [ "input.txt"; "model.json"; "readback.json"; "plan.json" ]

        Directory.EnumerateFiles folder
        |> Seq.map (fun path -> (leaf path).ToLowerInvariant(), path)
        |> Seq.filter (fst >> included)
        |> Seq.sortBy fst
        |> Seq.map (fun (name, path) -> name, Str(hash path))
        |> List.ofSeq
        |> Obj

    let private fingerprint files =
        J.encode files
        |> Encoding.UTF8.GetBytes
        |> SHA256.HashData
        |> Convert.ToHexString

    let sealInputs folder =
        let files = inputs folder
        J.save (folder </> "manifest.json") (Obj [ "files", files; "inputsHash", Str(fingerprint files) ])

    let capture folder =
        let files = inputs folder
        let current = fingerprint files
        let path = folder </> "manifest.json"

        if File.Exists path then
            let manifest = J.read path

            require
                (same (J.str "inputsHash" manifest) current && J.equal files manifest["files"])
                "Файлы выгрузки изменились после расчёта. Проверьте manifest.json."

        current

    let unchanged folder digest = require (same (capture folder) digest) "Файлы выгрузки изменились во время чтения."

    let stamp folder digest model =
        unchanged folder digest

        [
            match J.tryGet "sha256" model with
            | Some hash -> "sha256", hash
            | None -> ()
            "inputsHash", Str digest
        ]

    let agrees digest model data =
        let sameField key value =
            match J.tryGet key data with
            | None -> true
            | Some(Str actual) -> value |> Option.exists (same actual)
            | _ -> false

        sameField "inputsHash" (Some digest)
        && sameField "sha256" (J.tryGet "sha256" model |> Option.map J.asString)

    let designValues model =
        for key in [ "mode"; "loadValues" ] do
            if J.has key model then
                require (model[key] = Int 0) "Поддерживаются только расчётные значения нагрузок."

    let checkName kind id (expected: string) (actual: string) =
        require (same expected actual) $"Отличается имя {kind} {id} в файлах выгрузки."

    let checkTitles (names: Map<int, string>) (other: Map<int, string>) =
        require (Seq.toList names.Keys = Seq.toList other.Keys) "Не совпадает набор загружений в файлах выгрузки."

        for KeyValue(id, title) in names do
            checkName "загружения" id title other[id]

    let inputTitles (input: NativeInput) = input.Names |> Map.toSeq |> Seq.map (fun (CaseId n, v) -> n, v) |> Map.ofSeq

    let modelTitles data =
        let rows = J.toRows (J.get "cases" data)
        Tables.index "cases" rows |> ignore

        rows
        |> Array.map (fun r ->
            require (r.Length >= 2) "Нет имени загружения в таблице 25."
            Cell.int r[0], Cell.text r[1])
        |> Map.ofArray

    let rawTitles raw =
        let names =
            J.get "names" raw
            |> J.props
            |> List.map (fun (k, v) -> positiveId "загружения" k, J.asString v)

        let result = Map.ofList names

        require
            (not result.IsEmpty
             && result.Count = names.Length
             && Seq.toList result.Keys = [ 1 .. result.Count ])
            "Нужны загружения с номерами от 1 подряд."

        result

    /// Отсутствующий раздел старого снимка не даёт сведений. Явный [] подтверждает отсутствие РСН.
    let combinations count sources =
        let read rows =
            rows
            |> J.asArray
            |> Array.mapi (fun i r ->
                let item = Plans.readCombination r

                require
                    (item.Factors.Length = count && Array.exists ((<>) 0.) item.Factors)
                    $"Неверные коэффициенты РСН {i + 1}."

                item)

        match List.choose (J.tryGet "rsn" >> Option.map read) sources with
        | [] -> [||]
        | first :: rest ->
            for current in rest do
                let matches (a: Combination) (b: Combination) = Array.forall2 (close 1e-10 1e-7) a.Factors b.Factors

                require
                    (first.Length = current.Length && Array.forall2 matches first current)
                    "В разных источниках не совпадают коэффициенты РСН."

                Array.iteri (fun i c -> checkName "РСН" (i + 1) first[i].Name c.Name) current

            first
