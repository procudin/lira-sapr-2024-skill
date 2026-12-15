namespace Lira.IO

open System
open System.Collections.Generic
open Lira

/// Разрешаем имена только в соответствующем пространстве номеров (узлы, КЭ).
module Targets =
    type Subject =
        | Nodes
        | Elements

    let private segment piece (ids: int array) =
        match piece with
        | Str "all" -> ids
        | Str "first" -> [| Array.head ids |]
        | Str "last" -> [| Array.last ids |]
        | Int n when n >= 1 && n <= ids.Length -> [| ids[n - 1] |]
        | _ -> reject "Указан отсутствующий участок пролёта. Нужен номер, first, last или all."

    let private group groups subject filter =
        J.fields [ "group" ] [ "level"; "i"; "j"; "piece" ] filter
        let tag = J.str "group" filter
        let unfiltered = (J.keys filter).Length = 1

        let indices =
            [
                for k in [ "i"; "j"; "level" ] do
                    match J.tryGet k filter with
                    | Some v -> yield k, J.intIn k (if k = "level" then 0 else 1) Int32.MaxValue v
                    | None -> ()
            ]

        let matches row = indices |> List.forall (fun (k, v) -> J.int k row = v)
        let nodes = subject = Nodes
        let piece = J.tryGet "piece" filter
        let ids key row = J.array key row |> Array.map (J.id key)

        match tag with
        | "all" ->
            require unfiltered "Группа all не поддерживает ограничения."
            ids (if nodes then "nodes" else "elements") groups
        | "columns"
        | "beamsX"
        | "beamsY" ->
            require (not nodes && J.has "members" groups) "Нужна группа стержней."

            J.array "members" groups
            |> Array.filter (fun v -> J.str "kind" v = tag && matches v)
            |> Array.collect (ids "elements" >> segment (Option.defaultValue (Str "all") piece))
        | "joints" ->
            require (nodes && piece.IsNone) "Укажите узлы сетки без piece."

            let joints =
                if J.has "levels" groups then
                    J.array "levels" groups
                    |> Array.collect (fun f -> J.array "joints" f |> Array.map (J.set "level" f["level"]))
                else
                    require (not (J.has "level" filter) && J.has "joints" groups) "Нет осей плиты или указан этаж."
                    J.array "joints" groups

            joints |> Array.filter matches |> Array.map (J.int "node")
        | "plates" ->
            require
                (not nodes && J.has "cells" groups && piece.IsNone && not (J.has "level" filter))
                "Нужна группа КЭ плиты."

            J.array "cells" groups |> Array.filter matches |> Array.map (J.int "element")
        | "supports"
        | "boundary" ->
            require (nodes && J.has tag groups && unfiltered) "Нужны номера узлов без фильтров."
            ids tag groups
        | _ -> reject $"Неизвестная группа «{tag}»."

    let resolve groups subject selection =
        let result =
            match selection with
            | Arr items -> Array.map (J.id "Номер объекта") items
            | Str _ -> group groups subject (Obj [ "group", selection ]) |> Array.sort
            | _ -> group groups subject selection |> Array.sort

        if result.Length = 0 || Array.distinct result <> result then
            reject $"Пустая или неоднозначная группа {J.encode selection}."

        result

    let loads groups data =
        let expand entry =
            let subject = if J.str "kind" entry = "node" then Nodes else Elements
            let targets = resolve groups subject entry["targets"]
            J.set "targets" (J.ints targets) entry

        let expandCase item = J.set "loads" (J.array "loads" item |> J.list expand) item
        J.set "cases" (J.array "cases" data |> J.list expandCase) data

    let details groups model rows =
        let known = J.array "elements" groups |> Array.map (J.asInt >> ElementId) |> Set.ofArray
        let properties = Dictionary<ElementId, Dictionary<string, Json>>()

        for row in rows do
            J.fields [ "targets" ] [ "sections"; "angle"; "start"; "end" ] row

            require
                ((J.keys row).Length > 1 && Tables.isFrame (J.int "systemLabel" model))
                "Укажите параметры стержней."

            for id in resolve groups Elements row["targets"] do
                let key = ElementId id
                require (known.Contains key) $"Нет КЭ {id}."

                if not (properties.ContainsKey key) then
                    properties.Add(key, Dictionary())

                for name, value in J.props row do
                    if name <> "targets" then
                        require (properties[key].TryAdd(name, value)) $"Повтор {name} в КЭ {id}."

        let ordered = properties.Keys |> Seq.sort |> Array.ofSeq

        let extra name attrs =
            let data =
                [|
                    for (ElementId id as key) in ordered do
                        let fields = properties[key]

                        if attrs |> List.exists fields.ContainsKey then
                            yield
                                Arr
                                    [|
                                        yield Int id
                                        for k in attrs do
                                            yield fields.GetValueOrDefault(k, J.empty)
                                    |]
                |]

            if data.Length = 0 then
                None
            else
                require (not (J.has name model)) $"Укажите {name} одним способом."
                Some(name, Arr data)

        [
            extra "hinges" [ "start"; "end" ]
            extra "designSections" [ "sections" ]
            extra "angles" [ "angle" ]
        ]
        |> List.choose id
        |> fun fields -> J.update fields model
