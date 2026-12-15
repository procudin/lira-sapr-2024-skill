namespace Lira.IO

open Lira

module Diff =
    let private index name rows =
        let data = J.asArray rows

        match name with
        | "loads" ->
            data
            |> Array.groupBy (fun row -> Obj [ for k in [ "case"; "target"; "code"; "direction" ] -> k, J.get k row ])
            |> Array.map (fun (key, items) ->
                let values = Array.map (J.get "values") items
                key, Arr(Array.sortBy (J.asArray >> Array.map J.asNum) values))
            |> Map.ofArray
        | "rsn"
        | "rsuRows" -> data |> Array.mapi (fun i row -> Int(i + 1), row) |> Map.ofArray
        | _ ->
            let table =
                data
                |> Array.map (fun row ->
                    let cells = J.asArray row
                    require (cells.Length > 0) $"Пустая строка {name}."
                    Int(Cell.int (J.toCell cells[0])), row)
                |> Map.ofArray

            require (table.Count = data.Length) $"{name} — номера строк повторяются."
            table

    let compare previous current inputs =
        let oldTables = J.get "tables" previous

        let oldInputs =
            J.tryGet "inputs" previous
            |> Option.filter (fun v ->
                v <> Null
                && [ "units"; "length" ] |> List.forall (fun k -> J.get k v = J.get k inputs))

        let pairs =
            [
                for n in [ 2; 3; 4; 9; 10; 14; 15; 17; 22; 28; 25; 24 ] do
                    let name = Tables.key (InputTable n)

                    if J.has name current then
                        name, J.tryGet name oldTables, current[name]
                for name in [ "loads"; "rsuRows" ] do
                    name, oldInputs |> Option.bind (J.tryGet name), inputs[name]
            ]

        let compared, unknown = ResizeArray<string>(), ResizeArray<string>()
        let delta, counts = ResizeArray<string * Json>(), ResizeArray<string * Json>()

        for name, old, fresh in pairs do
            match old with
            | None
            | Some Null -> unknown.Add name
            | Some data ->
                compared.Add name
                let before, after = index name data, index name fresh
                let added, removed, changed = ResizeArray<Json>(), ResizeArray<Json>(), ResizeArray<Json>()

                for key in Set.union (Set.ofSeq before.Keys) (Set.ofSeq after.Keys) do
                    let a, b = before.TryFind key, after.TryFind key
                    let row = Obj [ "id", key; "before", defaultArg a Null; "after", defaultArg b Null ]

                    match a, b with
                    | None, Some _ -> added.Add row
                    | Some _, None -> removed.Add row
                    | Some x, Some y when not (J.equal x y) -> changed.Add row
                    | _ -> ()

                if added.Count + removed.Count + changed.Count > 0 then
                    let groups = [ "added", added; "removed", removed; "changed", changed ]
                    delta.Add(name, Obj [ for k, group in groups -> k, Arr(group.ToArray()) ])
                    counts.Add(name, Obj [ for k, group in groups -> k, Int group.Count ])

        Obj
            [
                "unknown", J.strings unknown
                "compared", J.strings compared
                "delta", Obj(List.ofSeq delta)
                "counts", Obj(List.ofSeq counts)
            ]

    let preview result =
        let delta =
            Obj
                [
                    for table, changes in J.get "delta" result |> J.props ->
                        table, Obj [ for k, rows in J.props changes -> k, (J.asArray rows |> Array.truncate 3 |> Arr) ]
                ]

        J.set "delta" delta result
