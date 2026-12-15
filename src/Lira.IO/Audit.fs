namespace Lira.IO

open System
open System.Collections.Generic
open System.IO
open Lira
open Lira.IO.Files

module Audit =
    let private supportsFor (supports: Map<NodeId, Set<Dof>>) group =
        group
        |> Array.choose (fun n -> supports.TryFind n |> Option.map (fun dofs -> n, dofs))

    let private frame label (audit: AuditTables) =
        let nodes = audit.Nodes()
        let elements, bars = audit.Elements nodes
        let graph = Connectivity<NodeId>()
        let segments = Array.init 3 (fun _ -> ResizeArray<ElementId * NodeId * NodeId>())
        let lengths = ResizeArray<float<m>>()
        let skew = ResizeArray<ElementId * NodeId * NodeId>()

        for ElementId eid as key, ids in bars do
            let a, b = ids[0], ids[1]
            let delta = Vector.sub nodes[a] nodes[b]
            let length = Vector.norm delta

            if length <= Mesh.epsilon then
                audit.Error "zero_length" $"КЭ {eid} имеет нулевую длину в пределах допуска."
            else
                if length < Mesh.minSize then
                    audit.Warn "short_member" $"КЭ {eid} короче 0,00001 м."

                graph.Join(a, b)
                lengths.Add length

                match
                    Vector.values delta
                    |> Array.indexed
                    |> Array.filter (fun (_, v) -> abs v > Mesh.epsilon)
                with
                | [| i, _ |] -> segments[i].Add(key, a, b)
                | _ -> skew.Add(key, a, b)

        let axial = segments |> Array.map _.ToArray()
        Geometry.orthogonal nodes axial audit.Error

        if skew.Count > 0 then
            Inclined.check nodes axial (skew.ToArray()) audit.Error

        audit.Assignments elements
        let supports = audit.Restraints nodes
        let isolated = nodes.Keys |> Seq.filter (graph.Contains >> not) |> Array.ofSeq

        for NodeId n in isolated do
            audit.Error "isolated_node" $"Узел {n} не входит ни в один непустой стержень."

        let components = graph.Components()
        let active = Dof.active label

        for group in components do
            let (NodeId seed) = group[0]
            let locked = supportsFor supports group
            let restrained = locked |> Array.map snd |> Set.unionMany

            let free =
                active
                |> Array.filter (fun dof -> Dof.translation dof && not (restrained.Contains dof))

            if free.Length > 0 then
                let directions = free |> Array.map string |> String.concat ", "
                audit.Error "free_component" $"Компонента от узла {seed} без поступательных связей по {directions}."
            elif Geometry.restrainedModes label locked nodes < active.Length then
                audit.Error
                    "rigid_motion"
                    $"В компоненте от узла {seed} заданные связи допускают поворот как жёсткого тела."

        if components.Length > 1 then
            audit.Warn "disconnected" $"Отдельных компонент стержней {components.Length}."

        let bound f =
            if lengths.Count = 0 then
                Null
            else
                Num(float (f (lengths :> seq<float<m>>)))

        let sizes =
            Obj
                [
                    "min", bound Seq.min
                    "max", bound Seq.max
                    "total", Num(float (Accurate.sum lengths))
                    "count", Int lengths.Count
                ]

        audit.Result
            nodes.Count
            elements.Count
            supports.Count
            components.Length
            isolated.Length
            [ "lengthsM", sizes; "skewCount", Int skew.Count ]

    let private slab (audit: AuditTables) =
        let nodes = audit.Nodes()
        let elements, plates = audit.Elements nodes

        let points swap =
            nodes
            |> Map.toArray
            |> Array.groupBy (fun (_, p) -> if swap then p.X else p.Y)
            |> Array.map (fun (line, data) ->
                line, data |> Array.map (fun (n, p) -> (if swap then p.Y else p.X), n) |> Array.sort)
            |> Map.ofArray

        let byX, byY = points true, points false
        let edges = Dictionary<NodeId * NodeId, ResizeArray<ElementId>>()
        let graph = Connectivity<ElementId>()
        let members = Dictionary<ElementId, NodeId array>()
        let used = HashSet<NodeId>()
        let rectangles = ResizeArray<Rectangle>()
        let areas = ResizeArray<float<m^2>>()

        for ElementId eid as key, ids in plates do
            let a, b, c, d = nodes[ids[0]], nodes[ids[1]], nodes[ids[2]], nodes[ids[3]]
            let width, height = b.X - a.X, c.Y - a.Y

            if
                width <= Mesh.epsilon
                || height <= Mesh.epsilon
                || b.Y <> a.Y
                || c.X <> a.X
                || d.X <> b.X
                || d.Y <> c.Y
            then
                audit.Error "order_or_shape" $"КЭ {eid} требует порядок ЛН, ПН, ЛВ, ПВ и ненулевые размеры по X и Y."
            else
                if min width height < Mesh.minSize then
                    audit.Error "short_side" $"Сторона КЭ {eid} короче 0,00001 м."

                rectangles.Add(a.X, b.X, a.Y, c.Y, key)
                areas.Add(width * height)
                graph.Add key
                members[key] <- ids
                used.UnionWith ids

                for i, j in Mesh.cellEdges do
                    let lo, hi = ids[i], ids[j]
                    let edge = min lo hi, max lo hi

                    if not (edges.ContainsKey edge) then
                        edges[edge] <- ResizeArray()

                    edges[edge].Add key
                    let p, q = nodes[lo], nodes[hi]

                    let found =
                        if p.Y = q.Y then
                            Geometry.interior byY[p.Y] p.X q.X
                        else
                            Geometry.interior byX[p.X] p.Y q.Y

                    match found with
                    | Some(NodeId n) -> audit.Error "hanging_node" $"Узел {n} внутри стороны КЭ {eid}."
                    | None -> ()

        for ElementId n in Geometry.overlaps (rectangles.ToArray()) do
            audit.Error "overlap" $"Внутренняя область КЭ {n} пересекает другую ячейку."

        for KeyValue((NodeId a, NodeId b), owners) in edges do
            if owners.Count > 2 then
                audit.Error "nonmanifold_edge" $"Сторона ({a}, {b}) принадлежит более чем двум ячейкам."
            elif owners.Count = 2 then
                graph.Join(owners[0], owners[1])

        let isolated = nodes.Keys |> Seq.filter (used.Contains >> not) |> Array.ofSeq

        for NodeId n in isolated do
            audit.Error "isolated_node" $"Узел {n} не участвует в ячейках."

        audit.Assignments elements
        let supports = audit.Restraints nodes
        let components = graph.Components()
        let shared = HashSet<NodeId>()

        for group in components do
            let (ElementId seed) = group[0]
            let corners = group |> Array.collect (fun e -> members[e]) |> Array.distinct

            if shared.Overlaps corners then
                audit.Error "corner_only" $"Компонента от КЭ {seed} касается другой только вершинами."

            shared.UnionWith corners

            if Geometry.restrainedModes 3 (supportsFor supports corners) nodes < 3 then
                audit.Error
                    "free_component"
                    $"Связи компоненты от КЭ {seed} не исключают перемещения как жёсткого тела."

        if components.Length > 1 then
            audit.Warn "disconnected" $"Раздельных компонент по сторонам КЭ {components.Length}."

        let area: float<m^2> = Accurate.sum areas

        audit.Result
            nodes.Count
            elements.Count
            supports.Count
            components.Length
            isolated.Length
            [ "areaM2", Num(float area) ]

    let model data =
        let label = J.int "systemLabel" data
        require (List.contains label [ 2; 3; 5 ]) "Нужен systemLabel 2, 3 или 5."
        let units value = J.fallback "units" (Obj []) value |> J.fallback "geometry" (Int 0)

        let tables =
            if J.has "nodes" data then
                data
            else
                J.fallback "tables" data data

        require (units data = Int 0 && units tables = Int 0) "Для аудита нужны координаты в метрах."

        require
            (J.fallback "systemLabel" (Int label) tables = Int label)
            "Признак схемы в таблицах не соответствует снимку."

        if J.has "selfWeight" tables then
            require (J.asNum tables["selfWeight"] > 0.) "Некорректный selfWeight."

        let audit = AuditTables(label, tables)
        if label = 3 then slab audit else frame label audit

    let build plate spec destination =
        require (not (Path.Exists destination)) $"Каталог уже существует. Выберите новый путь вместо {destination}."
        let data, groups = if plate then Meshing.slab spec else Meshing.frame spec
        let report = model data

        if J.str "status" report <> "ok" then
            report
        else
            newFolder destination |> ignore

            let paths =
                [
                    for key, content in [ "model", data; "groups", groups; "audit", report ] do
                        let path = destination </> (key + ".json")
                        J.save path content
                        yield key, Str(full path)
                ]

            J.set "files" (Obj paths) report
