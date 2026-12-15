namespace Lira.IO

open System.Collections.Generic
open Lira

module ReactionForces =
    let read folder table (titles: string array) (geometry: FrameGeometry) =
        let groups = titles.Length
        let data = Array.init groups (fun _ -> Dictionary<ElementId, SortedDictionary<CutId, LocalCut>>())

        for row in Csv.forces folder table do
            Csv.checkCaption table titles row

            if not row.Heading then
                review ((row["КОЭ/ТИП КЭ"].Split('/') |> Array.last).Trim() = "10") $"{row.Where}. Требуется КЭ 10."

                review
                    ([ "RY"; "RZ"; "BW"; "TW" ] |> List.forall (fun k -> number row[k] = 0.))
                    $"{row.Where}. Отпор грунта или депланация."

                let group = Csv.group table row
                let eid, cut = Csv.id row["ЭЛЕМ"], Csv.id row["СЕЧ"]
                let key = ElementId eid

                require
                    (group <= groups && geometry.Members.ContainsKey key)
                    $"{row.Where}. Другой набор загружений или элементов."

                let bars = data[group - 1]

                if not (bars.ContainsKey key) then
                    bars.Add(key, SortedDictionary<CutId, LocalCut>())

                let force k = number row[k] * 1.<kN>
                let moment k = number row[k] * 1.<kN m>

                let values =
                    {
                        Axial = force "N"
                        ShearY = force "QY"
                        ShearZ = force "QZ"
                        Moment = Vector.make (moment "MX") (moment "MY") (moment "MZ")
                    }

                require (bars[key].TryAdd(CutId cut, values)) $"{row.Where}. Повтор сечения {cut} у КЭ {eid}."

        let mutable counts = Map.empty

        let results =
            data
            |> Array.mapi (fun idx bars ->
                let missing =
                    geometry.Members.Keys
                    |> Seq.filter (bars.ContainsKey >> not)
                    |> Seq.map (fun (ElementId n) -> string n)
                    |> String.concat ", "

                require (missing = "") $"В группе {idx + 1} отсутствуют элементы [{missing}]."

                [
                    for KeyValue(ElementId eid as key, cuts) in bars do
                        let n = cuts.Count

                        require
                            (n >= 2
                             && Seq.last cuts.Keys = CutId n
                             && (idx = 0 || counts.TryFind key = Some n))
                            $"Группа {idx + 1}, КЭ {eid}. Пропуск сечения или менее двух сечений."

                        if idx = 0 then
                            counts <- counts.Add(key, n)

                        yield key, Array.ofSeq cuts.Values
                ]
                |> Map.ofList)

        results, counts
