namespace Lira.IO

open System.IO
open Lira
open Lira.IO.Files

type StudyInput =
    {
        Study: Json
        Model: Json
        Groups: Json
        Loads: Json
        Audit: Json
    }

    member x.Files =
        [ "study", x.Study; "model", x.Model; "groups", x.Groups; "loads", x.Loads; "audit", x.Audit ]

module Prepare =
    let private catalog folder plate spec raw =
        match J.tryGet "catalog" spec with
        | None -> raw
        | Some data ->
            let rules = J.asArray data

            require
                (not (J.has "stiffnesses" raw) && rules.Length > 0)
                "При непустом catalog не задавайте готовые строки stiffnesses."

            require (not plate || rules.Length = 1) "Сетка плиты использует одно сечение."

            let rows =
                rules
                |> Array.mapi (fun i r -> Profiles.section folder plate (SectionId(i + 1)) r)

            J.set "stiffnesses" (Arr rows) raw

    let private groupIds model groups =
        let ids key = J.array key model |> J.list (J.asArray >> Array.head)

        let supports =
            if J.has "supports" groups then
                groups
            else
                // COM возвращает строку и у свободного узла, у которого все степени пусты.
                let fixedNodes =
                    J.array "restraints" model
                    |> Array.map J.asArray
                    |> Array.filter (fun row -> row[1..] |> Array.exists (fun v -> v = Int 1 || v = Str "1"))
                    |> J.list Array.head

                J.set "supports" fixedNodes groups

        J.update [ "nodes", ids "nodes"; "elements", ids "elements" ] supports

    let build folder spec =
        let key =
            match [ "grid"; "slab"; "model" ] |> List.filter (fun k -> J.has k spec) with
            | [ key ] -> key
            | _ -> reject "Нужен ровно один объект grid, slab или model."

        J.fields [ key; "loads" ] [ "catalog"; "details" ] spec
        let label = J.int "systemLabel" spec[key]
        require (Tables.isFrame label || label = 3) "Проверьте признак схемы."
        let raw = catalog folder (label = 3) spec spec[key]

        let geometry, initial =
            match key with
            | "grid" -> Meshing.frame raw
            | "slab" -> Meshing.slab raw
            | _ -> raw, Obj [ "systemLabel", Int label ]

        require (J.fallback "loadValues" (Int 0) geometry = Int 0) "Нужны расчётные нагрузки."
        let audit = Audit.model geometry

        if J.str "status" audit <> "ok" then
            let errors =
                J.array "errors" audit
                |> Array.truncate 4
                |> Array.map (J.str "message")
                |> String.concat " "

            reject $"Ошибки при проверке геометрии. {errors}"

        let groups = groupIds geometry initial

        let model =
            J.fallback "details" J.empty spec
            |> J.asArray
            |> Targets.details groups geometry

        let settings = Model.validate true model
        let loads = Targets.loads groups spec["loads"]
        let plan = Plans.validate loads
        Plans.checkGeometry (Model.topology label 1.<m> model) plan
        let weight = settings.SelfWeight.IsSome

        require
            (not weight || plan.Mode = Extend)
            "Для сохранения собственного веса используйте extend, иначе уберите selfWeight."

        for c in plan.Cases do
            let (CaseId n) = c.Id
            require ((weight && n = 1) || c.Loads.Length > 0) $"Пустое загружение {n}."

        {
            Study = spec
            Model = model
            Groups = groups
            Loads = loads
            Audit = J.update (Plans.counts plan) audit
        }

    let save folder (input: StudyInput) =
        newFolder folder |> ignore

        [
            for key, value in input.Files do
                let path = folder </> (key + ".json")
                J.save path value
                yield key, hash path
        ]
        |> Map.ofList

    let verify folder hashes =
        for KeyValue(key, digest) in hashes do
            let path = folder </> (key + ".json")
            verifyHash path digest $"Изменился подготовленный файл {path}."

    /// Сравниваем направляющие косинусы. Разворот меняет местные оси и проекции нагрузок.
    let changes before after =
        let system = J.int "systemLabel" before
        let rows data = J.array "nodes" data
        let ids data = rows data |> Array.map (J.asArray >> Array.head)

        if
            not (
                Tables.isFrame system
                && J.equal (J.remove [ "nodes" ] before) (J.remove [ "nodes" ] after)
                && ids before = ids after
            )
        then
            None
        else
            let axes data =
                let geometry = Model.topology system 1.<m> data

                [|
                    for KeyValue(_, (kind, conn)) in geometry.Elements do
                        require (kind = 10) "Ожидался стержень КЭ 10."
                        let d = Vector.sub geometry.Nodes[conn[1]] geometry.Nodes[conn[0]]
                        let len = Vector.norm d
                        require (len > 0.<m>) "Нельзя сравнить направление стержня нулевой длины."
                        yield! (Vector.values d |> Array.map (fun v -> v / len))
                |]
            // Только погрешность вычисления безразмерных направляющих косинусов.
            if not (Array.forall2 (close 1e-12 1e-12) (axes before) (axes after)) then
                None
            else
                Some
                    [|
                        for a, b in Array.zip (rows before) (rows after) do
                            if not (J.equal a b) then
                                yield b
                    |]
