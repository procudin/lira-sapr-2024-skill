namespace Lira

open System
open System.Collections.Generic

type Segment2D = float<m> * float<m> * float<m> * ElementId
type Rectangle = float<m> * float<m> * float<m> * float<m> * ElementId

module Geometry =
    let private eps = Mesh.epsilon

    let private firstTrue count condition =
        let mutable left, right = 0, count

        while left < right do
            let mid = left + (right - left) / 2
            if condition mid then right <- mid else left <- mid + 1

        left

    let interior (points: (float<m> * NodeId) array) lo hi =
        let i = firstTrue points.Length (fun i -> fst points[i] > lo + eps)

        if i < points.Length && fst points[i] < hi - eps then
            Some(snd points[i])
        else
            None

    /// Пересечение внутренних частей взаимно перпендикулярных отрезков.
    /// При проходе по X дерево хранит максимальный правый конец на диапазоне Y.
    let crossings (horizontal: Segment2D array) (vertical: Segment2D array) =
        seq {
            let n = horizontal.Length

            if n > 0 && vertical.Length > 0 then
                let ys = horizontal |> Array.map (fun (_, _, y, e) -> y, e) |> Array.sort
                let pos = ys |> Array.mapi (fun i (_, e) -> e, i) |> Map.ofArray
                let empty = Double.NegativeInfinity * 1.<m>, ElementId 0
                let tree = Array.create (2 * n) empty
                let lines = Array.sort horizontal
                let mutable cursor = 0

                for lo, hi, x, e in Array.sortBy (fun (_, _, x, _) -> x) vertical do
                    while cursor < n && (let a, _, _, _ = lines[cursor] in a < x - eps) do
                        let _, right, _, id = lines[cursor]
                        cursor <- cursor + 1
                        let mutable j = n + pos[id]
                        tree[j] <- right, id

                        while j > 1 do
                            j <- j / 2
                            tree[j] <- max tree[2 * j] tree[2 * j + 1]

                    let mutable a = n + firstTrue n (fun i -> fst ys[i] > lo + eps)
                    let mutable b = n + firstTrue n (fun i -> fst ys[i] >= hi - eps)
                    let mutable best = empty

                    while a < b do
                        if a % 2 = 1 then
                            best <- max best tree[a]
                            a <- a + 1

                        if b % 2 = 1 then
                            b <- b - 1
                            best <- max best tree[b]

                        a <- a / 2
                        b <- b / 2

                    if fst best > x + eps then
                        yield snd best, e
        }

    /// Обход границ прямоугольников слева направо. Закрытие стороны предшествует открытию.
    /// Деревья Фенвика считают нижние и верхние границы, поэтому касание допустимо.
    let overlaps (rects: Rectangle array) =
        let ys =
            rects
            |> Array.collect (fun (_, _, a, b, _) -> [| a; b |])
            |> Array.distinct
            |> Array.sort

        let index = ys |> Array.mapi (fun i v -> v, i + 1) |> Map.ofArray
        let starts, ends = Array.zeroCreate (ys.Length + 1), Array.zeroCreate (ys.Length + 1)

        let update (tree: int array) i change =
            let mutable pos = i

            while pos < tree.Length do
                tree[pos] <- tree[pos] + change
                pos <- pos + (pos &&& -pos)

        let prefix (tree: int array) i =
            let mutable pos, total = i, 0

            while pos > 0 do
                total <- total + tree[pos]
                pos <- pos - (pos &&& -pos)

            total

        let events =
            rects
            |> Array.collect (fun (l, r, a, b, e) -> [| l, 1, a, b, e; r, -1, a, b, e |])
            |> Array.sort

        [|
            for _, delta, a, b, e in events do
                if delta > 0 && prefix starts (index[b] - 1) > prefix ends index[a] then
                    yield e

                update starts index[a] delta
                update ends index[b] delta
        |]

    let orthogonal (points: Map<NodeId, Position>) (segments: (ElementId * NodeId * NodeId) array array) error =
        let xyz = points |> Map.map (fun _ p -> Vector.values p |> Array.map (Mesh.round 7))

        let lines axis =
            let s, t =
                match axis with
                | 0 -> 1, 2
                | 1 -> 0, 2
                | _ -> 0, 1

            let line (p: float<m> array) = p[s], p[t]

            let coords =
                xyz
                |> Map.toArray
                |> Array.groupBy (snd >> line)
                |> Array.map (fun (key, items) -> key, items |> Array.map (fun (n, p) -> p[axis], n) |> Array.sort)
                |> Map.ofArray

            let bars = segments[axis] |> Array.groupBy (fun (_, a, _) -> line xyz[a])

            for key, items in bars do
                let intervals =
                    items
                    |> Array.map (fun (e, a, b) ->
                        let l, r = (xyz[a][axis]), (xyz[b][axis])
                        min l r, max l r, e)
                    |> Array.sort

                let mutable last, previous = Double.NegativeInfinity * 1.<m>, 0

                for lo, hi, ElementId eid in intervals do
                    if lo < last - eps then
                        error "overlap" $"КЭ {previous} и {eid} наложены на одной оси."

                    if hi > last then
                        last <- hi
                        previous <- eid

                    match interior coords[key] lo hi with
                    | Some(NodeId n) -> error "interior_node" $"Узел {n} внутри КЭ {eid} не является его концом."
                    | None -> ()

        for axis in 0..2 do
            if segments[axis].Length > 0 then
                lines axis

        for s, t, plane in [ 0, 1, 2; 0, 2, 1; 1, 2, 0 ] do
            let byPlane axis other =
                segments[axis]
                |> Array.map (fun (id, a, b) ->
                    let p, q = xyz[a], xyz[b]
                    let x, y = p[axis], q[axis]
                    p[plane], (min x y, max x y, p[other], id))
                |> Array.groupBy fst
                |> Array.map (fun (z, group) -> z, Array.map snd group)
                |> Map.ofArray

            let h, v = byPlane s t, byPlane t s

            for KeyValue(z, hor) in h do
                match v.TryFind z with
                | Some ver ->
                    for ElementId a, ElementId b in crossings hor ver do
                        error "crossing" $"КЭ {a} и {b} пересекаются без общего узла."
                | None -> ()

    /// Ранг связей относительно жёстких перемещений всей компоненты, без проверки внутренних механизмов.
    let restrainedModes label (supports: (NodeId * Set<Dof>) array) (points: Map<NodeId, Position>) =
        if supports.Length = 0 then
            0
        else
            let origin = points[fst supports[0]]

            let scale =
                supports
                |> Array.map (fun (n, _) -> Vector.distance points[n] origin)
                |> Array.max
                |> max 1.<m>

            let active = Dof.active label
            let basis = ResizeArray<float array>()

            for node, axes in supports do
                if basis.Count < active.Length then
                    let p = Vector.sub points[node] origin |> Vector.scale (1. / scale)
                    let x, y, z = p.X, p.Y, p.Z

                    let rows =
                        match label with
                        | 2 -> [| [| 1.; 0.; z |]; [| 0.; 1.; -x |]; [| 0.; 0.; 1. |] |]
                        | 3 -> [| [| 1.; y; -x |]; [| 0.; 1.; 0. |]; [| 0.; 0.; 1. |] |]
                        | _ ->
                            [|
                                [| 1.; 0.; 0.; 0.; z; -y |]
                                [| 0.; 1.; 0.; -z; 0.; x |]
                                [| 0.; 0.; 1.; y; -x; 0. |]
                                [| 0.; 0.; 0.; 1.; 0.; 0. |]
                                [| 0.; 0.; 0.; 0.; 1.; 0. |]
                                [| 0.; 0.; 0.; 0.; 0.; 1. |]
                            |]

                    for dof, row in Array.zip active rows do
                        if axes.Contains dof && basis.Count < active.Length then
                            for b in basis do
                                let projection = Array.map2 (*) row b |> Array.sum

                                for i = 0 to b.Length - 1 do
                                    row[i] <- row[i] - projection * b[i]

                            let length = sqrt (row |> Array.sumBy (fun a -> a * a))

                            if length > 1e-10 then
                                basis.Add(row |> Array.map (fun a -> a / length))

            basis.Count

type Connectivity<'key when 'key: equality and 'key: not null>() =
    let graph = Dictionary<'key, ResizeArray<'key>>()

    member _.Add n =
        if not (graph.ContainsKey n) then
            graph[n] <- ResizeArray()

    member x.Join(a, b) =
        x.Add a
        x.Add b
        graph[a].Add b
        graph[b].Add a

    member _.Contains n = graph.ContainsKey n

    member _.Components() =
        let seen = HashSet<'key>()

        [|
            for start in graph.Keys do
                if seen.Add start then
                    let todo = Stack<'key>()
                    let group = ResizeArray<'key>()
                    todo.Push start

                    while todo.Count > 0 do
                        let n = todo.Pop()
                        group.Add n

                        for other in graph[n] do
                            if seen.Add other then
                                todo.Push other

                    yield group.ToArray()
        |]
