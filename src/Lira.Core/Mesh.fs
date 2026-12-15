namespace Lira

open System
open System.Collections.Generic

[<RequireQualifiedAccess>]
type Dof =
    | X
    | Y
    | Z
    | UX
    | UY
    | UZ
    | W

module Dof =
    let all = [| Dof.X; Dof.Y; Dof.Z; Dof.UX; Dof.UY; Dof.UZ; Dof.W |]

    let active =
        function
        | 2 -> [| Dof.X; Dof.Z; Dof.UY |]
        | 3 -> [| Dof.Z; Dof.UX; Dof.UY |]
        | 5 -> all[..5]
        | _ -> reject "Поддерживаются только признаки 2, 3 и 5."

    let check label (NodeId n) column =
        require (column >= 1 && column <= all.Length) $"Узел {n}, неизвестная степень свободы {column}."

        if label = 2 || label = 3 || label = 5 then
            let axis = all[column - 1]
            require (Array.contains axis (active label)) $"Узел {n}, неактивная связь {axis}."

    let translation =
        function
        | Dof.X
        | Dof.Y
        | Dof.Z -> true
        | _ -> false

[<RequireQualifiedAccess>]
type Part =
    | Column
    | BeamX
    | BeamY

module Part =
    let name =
        function
        | Part.Column -> "columns"
        | Part.BeamX -> "beamsX"
        | Part.BeamY -> "beamsY"

    let all = [ Part.Column; Part.BeamX; Part.BeamY ]
    let kinds label = if label = 2 then all[..1] else all

type MemberPlan = { Sections: SectionId array; Divisions: int array }

type FramePlan =
    {
        System: int
        Xs: float<m> array
        Ys: float<m> array
        Levels: float<m> array
        Parts: Map<Part, MemberPlan>
        Supports: Map<int * int, Set<Dof>>
    }

type SlabPlan =
    {
        Xs: float<m> array
        Ys: float<m> array
        Openings: Set<int * int>
        Edges: Map<string, Set<Dof>>
        Overrides: Map<int * int, Set<Dof>>
    }

type MeshElement = { Nodes: NodeId array; Stiffness: SectionId }
type Mesh = { Points: Position array; Elements: MeshElement array; Supports: Map<NodeId, Set<Dof>> }

type MemberPath =
    {
        Part: Part
        I: int
        J: int
        Level: int
        Section: SectionId
        Path: NodeId array
        Elements: ElementId array
    }

type GridLine =
    {
        Nodes: IReadOnlyList<NodeId>
        Parts: Map<Part, IReadOnlyList<ElementId>>
        Joints: IReadOnlyList<int * int * NodeId>
    }

type FrameGroups = { AxesX: GridLine array; AxesY: GridLine array; Floors: GridLine array; Paths: MemberPath array }

type SlabGroups =
    {
        AxesX: GridLine array
        AxesY: GridLine array
        Joints: (int * int * NodeId) array
        Cells: (int * int) array
        Edges: Map<string, NodeId array>
        Boundary: Set<NodeId>
    }

module Mesh =
    let maxNodes, maxElements = 30000, 60000
    let epsilon = 1e-7<m>
    let minSize = 1e-5<m>
    let round decimals (v: float<m>) = Math.Round(float v, (decimals: int), MidpointRounding.ToEven) * 1.<m>
    let sides = [ "left"; "right"; "bottom"; "top" ]
    let cellEdges = [ 0, 1; 2, 3; 0, 2; 1, 3 ]
    // Списки наполняются при нумерации. Наружу передаём только представления для чтения.
    type private LineBuilder() =
        member val Nodes = ResizeArray<NodeId>()
        member val Parts = Part.all |> List.map (fun kind -> kind, ResizeArray<ElementId>()) |> Map.ofList
        member val Joints = ResizeArray<int * int * NodeId>()

        member x.Finish() : GridLine =
            {
                Nodes = x.Nodes.AsReadOnly()
                Parts = x.Parts |> Map.map (fun _ ids -> ids.AsReadOnly() :> IReadOnlyList<_>)
                Joints = x.Joints.AsReadOnly()
            }

    let private grid n = Array.init n (fun _ -> LineBuilder())
    let private finish (lines: LineBuilder array) = lines |> Array.map _.Finish()

    let private estimate (plan: FramePlan) =
        let nx, ny, nf = plan.Xs.Length, plan.Ys.Length, plan.Levels.Length - 1
        let mutable total = 0L
        let mutable nodes = int64 nx * int64 ny * int64 (nf + 1)

        for KeyValue(kind, detail) in plan.Parts do
            let coords, copies =
                match kind with
                | Part.Column -> plan.Levels, nx * ny
                | Part.BeamX -> plan.Xs, nf * ny
                | Part.BeamY -> plan.Ys, nf * nx

            let n = detail.Divisions

            for i = 0 to n.Length - 1 do
                require
                    ((coords[i + 1] - coords[i]) / float n[i] >= minSize)
                    $"Слишком мелкая разбивка {Part.name kind}. Минимальная длина КЭ 0,00001 м."

            let count = Array.sum n
            total <- total + int64 count * int64 copies
            nodes <- nodes + int64 (count - n.Length) * int64 copies

        require
            (nodes <= int64 maxNodes && total <= int64 maxElements)
            $"Запрос даёт {nodes} узлов и {total} КЭ. Пределы {maxNodes} и {maxElements}."

        int nodes, int total

    let frame (plan: FramePlan) =
        let nodeCount, elementCount = estimate plan
        let nx, ny, nf = plan.Xs.Length, plan.Ys.Length, plan.Levels.Length - 1
        let ax, ay, floors = grid nx, grid ny, grid (nf + 1)
        let nodes, bars = ResizeArray<Position>(nodeCount), ResizeArray<MeshElement>(elementCount)
        let paths = ResizeArray<MemberPath>()
        let supports = ResizeArray<NodeId * Set<Dof>>()
        let joints = Array3D.zeroCreate<NodeId> nx ny (nf + 1)

        let add xyz i j k =
            let id = NodeId(nodes.Count + 1)
            nodes.Add xyz

            if i >= 0 then
                ax[i].Nodes.Add id

            if j >= 0 then
                ay[j].Nodes.Add id

            if k >= 0 then
                floors[k].Nodes.Add id

            id

        for k = 0 to nf do
            for j = 0 to ny - 1 do
                for i = 0 to nx - 1 do
                    let id = add (Vector.make plan.Xs[i] plan.Ys[j] plan.Levels[k]) i j k
                    joints[i, j, k] <- id
                    floors[k].Joints.Add(i + 1, j + 1, id)

                    if k = 0 then
                        let axes = plan.Supports[i + 1, j + 1]

                        if not axes.IsEmpty then
                            supports.Add(id, axes)

        require (supports.Count > 0) "Не задано ни одной опоры."
        let point (NodeId index) = nodes[index - 1]

        for k in 1..nf do
            for kind in Part.kinds plan.System do
                let vertical, alongX, alongY = kind = Part.Column, kind = Part.BeamX, kind = Part.BeamY
                let detail = plan.Parts[kind]
                let section = detail.Sections[k - 1]

                for j in 0 .. ny - 1 - (if alongY then 1 else 0) do
                    for i in 0 .. nx - 1 - (if alongX then 1 else 0) do
                        let n =
                            detail.Divisions[if vertical then k - 1
                                             elif alongX then i
                                             else j]

                        let a = joints[i, j, (if vertical then k - 1 else k)]
                        let b = joints[(if alongX then i + 1 else i), (if alongY then j + 1 else j), k]
                        let path = Array.create (n + 1) a
                        path[n] <- b

                        for s = 1 to n - 1 do
                            let offset = Vector.sub (point b) (point a) |> Vector.map (fun v -> v * float s / float n)
                            let xyz = Vector.add (point a) offset |> Vector.map (round 9)

                            path[s] <-
                                add
                                    xyz
                                    (if alongX then -1 else i)
                                    (if alongY then -1 else j)
                                    (if vertical then -1 else k)

                        let ids =
                            Array.init n (fun index ->
                                bars.Add { Nodes = path[index .. index + 1]; Stiffness = section }
                                ElementId bars.Count)

                        floors[k].Parts[kind].AddRange ids

                        if not alongX then
                            ax[i].Parts[kind].AddRange ids

                        if not alongY then
                            ay[j].Parts[kind].AddRange ids

                        paths.Add
                            {
                                Part = kind
                                I = i + 1
                                J = j + 1
                                Level = k
                                Section = section
                                Path = path
                                Elements = ids
                            }

        require (nodes.Count = nodeCount && bars.Count = elementCount) "Ошибка нумерации сетки."

        { Points = nodes.ToArray(); Elements = bars.ToArray(); Supports = Map.ofSeq supports },
        { AxesX = finish ax; AxesY = finish ay; Floors = finish floors; Paths = paths.ToArray() }

    let slab (plan: SlabPlan) =
        let nx, ny = plan.Xs.Length, plan.Ys.Length

        require
            (nx * ny <= maxNodes && (nx - 1) * (ny - 1) <= maxElements)
            $"До удаления отверстий допускается до {maxNodes} узлов и {maxElements} КЭ."

        let corners i j = [| i, j; i + 1, j; i, j + 1; i + 1, j + 1 |]

        let cells =
            [|
                for j in 1 .. ny - 1 do
                    for i in 1 .. nx - 1 do
                        if not (plan.Openings.Contains(i, j)) then
                            yield i, j
            |]

        require (cells.Length > 0) "Вырезы удалили всю плиту."

        let vertices =
            cells
            |> Array.collect (fun (i, j) -> corners i j)
            |> Array.distinct
            |> Array.sortBy (fun (i, j) -> j, i)

        let ax, ay = grid nx, grid ny
        let edges = sides |> List.map (fun key -> key, ResizeArray<NodeId>()) |> Map.ofList
        let joints = vertices |> Array.mapi (fun idx (i, j) -> i, j, NodeId(idx + 1))

        let nodes =
            joints
            |> Array.map (fun (i, j, node) ->
                ax[i - 1].Nodes.Add node
                ay[j - 1].Nodes.Add node

                if i = 1 then
                    edges["left"].Add node

                if i = nx then
                    edges["right"].Add node

                if j = 1 then
                    edges["bottom"].Add node

                if j = ny then
                    edges["top"].Add node

                Vector.make plan.Xs[i - 1] plan.Ys[j - 1] 0.<m>)

        let refs = joints |> Array.map (fun (i, j, n) -> (i, j), n) |> Map.ofArray
        let counts = Dictionary<NodeId * NodeId, int>()

        let elements =
            cells
            |> Array.map (fun (i, j) ->
                let ids = corners i j |> Array.map (fun key -> refs[key])

                for a, b in cellEdges do
                    let key = ids[a], ids[b]
                    counts[key] <- counts.GetValueOrDefault(key, 0) + 1

                { Nodes = ids; Stiffness = SectionId 1 })

        let boundary =
            [
                for KeyValue((a, b), count) in counts do
                    if count = 1 then
                        yield a
                        yield b
            ]
            |> Set.ofList

        let mutable restraints = Map.empty<NodeId, Set<Dof>>

        for KeyValue(side, flags) in plan.Edges do
            require (flags.IsEmpty || edges[side].Count > 0) $"На границе {side} нет узлов."

            for n in edges[side] do
                let old = restraints.TryFind n |> Option.defaultValue Set.empty
                restraints <- restraints.Add(n, Set.union old flags)

        for KeyValue(key, flags) in plan.Overrides do
            let n = refs.TryFind key |> expect $"Неверная или повторная позиция опоры {key}."
            restraints <- restraints.Add(n, flags)

        let supports = restraints |> Map.filter (fun _ mask -> not mask.IsEmpty)
        require (not supports.IsEmpty) "Не задано ни одной опоры."

        { Points = nodes; Elements = elements; Supports = supports },
        {
            AxesX = finish ax
            AxesY = finish ay
            Joints = joints
            Cells = cells
            Edges = Map.map (fun _ (a: ResizeArray<NodeId>) -> a.ToArray()) edges
            Boundary = boundary
        }
