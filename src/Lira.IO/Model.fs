namespace Lira.IO

open System
open Lira

module Model =
    let private barRow table (row: Json array) =
        let id = J.id "Номер стержня" row[0]

        match table with
        | InputTable 15 ->
            let cells = Array.create 15 Cell.Empty
            cells[0] <- Cell.Integer id

            for side in 1..2 do
                for item in J.asArray row[side] do
                    let name = J.asString item
                    let column = 7 * (side - 1) + Direction.code (Direction.parse name)
                    require (cells[column] = Cell.Empty) $"Повтор шарнира {name}, КЭ {id}."
                    cells[column] <- Cell.Integer 0

            cells
        | InputTable 17 -> [| Cell.Integer id; Cell.Real(J.numIn "Угол стержня" -360. 360. row[1]) |]
        | InputTable 22 -> [| Cell.Integer id; Cell.Integer(J.intIn "Сечения" 2 Int32.MaxValue row[1]) |]
        | _ -> reject "Неизвестный параметр стержня."

    let private rows (InputTable n as table) value =
        let name = Tables.field table

        let width =
            match n with
            | 2 -> 4
            | 3
            | 15 -> 3
            | 4 -> 8
            | 9 -> 9
            | 10
            | 17
            | 22 -> 2
            | _ -> reject $"Не поддерживается таблица {n}."

        let data = J.asArray value
        require (data.Length > 0) $"{name} должен быть непустым массивом строк."

        let result =
            data
            |> Array.map (fun item ->
                let row = J.asArray item
                require (row.Length = width) $"Неверная ширина строки в {name}. Требуется {width}."

                if n = 15 || n = 17 || n = 22 then
                    barRow table row
                else
                    let cells = Array.map J.toCell row
                    Array.iter (Cell.text >> ignore) cells

                    match n with
                    | 2 ->
                        for x in cells[1..] do
                            number (Cell.text x) |> ignore
                    | 3 ->
                        let kind = positiveId "тип КЭ" (Cell.text cells[1])
                        let ids = Tables.nodeIds cells[2]

                        if kind = 10 then
                            require (ids.Length = 2 && ids[0] <> ids[1]) "Для КЭ 10 укажите два разных узла."

                        if kind = 11 then
                            require
                                (ids.Length = 4 && (Array.distinct ids).Length = 4)
                                "Для КЭ 11 требуются четыре разных узла."
                    | 4 ->
                        for x in cells[1..] do
                            require
                                (List.contains (Cell.text x) [ ""; "1" ])
                                "Для связи укажите 1, для свободной степени — null."
                    | 10 -> positiveId "жёсткости" (Cell.text cells[1]) |> ignore
                    | _ -> ()

                    cells)

        Tables.index name result |> ignore
        result

    let topology system units snapshot =
        Tables.topology system units (J.toRows (J.get "nodes" snapshot)) (J.toRows (J.get "elements" snapshot))

    let validate creating spec =
        let fields = Tables.order |> List.map Tables.field
        require (J.props spec <> []) "Ожидается непустой объект JSON."

        if creating then
            J.fields
                [ "nodes"; "elements"; "systemLabel" ]
                ("description" :: "loadValues" :: "selfWeight" :: fields)
                spec
        else
            J.fields [] (List.except [ "stiffnesses" ] fields) spec

        let data =
            [
                for key in Tables.order do
                    match J.tryGet (Tables.field key) spec with
                    | Some values -> yield key, rows key values
                    | None -> ()
            ]
            |> Map.ofList

        let table n = data.TryFind(InputTable n) |> Option.defaultValue [||]
        let system = J.tryGet "systemLabel" spec |> Option.map J.asInt
        let description = J.fallback "description" (Str "") spec |> J.asString
        require (description.Length <= 255) "Слишком длинное описание."
        let mode = J.fallback "loadValues" (Int 0) spec |> J.intIn "loadValues" 0 1
        let weight = J.tryGet "selfWeight" spec |> Option.map J.asNum

        match system with
        | Some label ->
            require (List.contains label [ 1; 2; 3; 4; 5; 6; 15 ]) "Неверный признак схемы."

            for n in [ 2; 3; 9 ] do
                for i, row in Array.indexed (table n) do
                    require (Cell.int row[0] = i + 1) $"При создании таблица {n} нумеруется от 1 без пропусков."

            let geometry = Tables.topology label 1.0<m> (table 2) (table 3)
            Tables.validateGeometry geometry data

            for row in table 4 do
                require (Cell.int row[0] <= geometry.Nodes.Count) "Связи указаны для отсутствующего узла."

            for row in table 10 do
                require
                    (Cell.int row[0] <= geometry.Elements.Count
                     && Cell.int row[1] <= (table 9).Length)
                    "Проверьте номер элемента и номер жёсткости."

            Tables.checkAssignments geometry (table 9) (table 10)

            match weight with
            | Some factor ->
                require
                    (single factor > 0.f
                     && Single.IsFinite(single factor)
                     && (table 10).Length = geometry.Elements.Count)
                    "Собственный вес требует положительного коэффициента и жёсткостей всех элементов."
            | None -> ()
        | None -> ()

        {
            SystemLabel = system
            LoadValues = mode
            SelfWeight = weight
            Description = description
            Tables = data
        }
