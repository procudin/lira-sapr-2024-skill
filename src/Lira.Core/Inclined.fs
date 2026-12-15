namespace Lira

open System.Collections.Generic

/// Пересечения с наклонными стержнями. Для осевых пар остаётся проход по координатным плоскостям.
module Inclined =
    let private eps = Mesh.epsilon
    type private Bounds = { Low: Position; High: Position }

    type private Segment =
        {
            Id: ElementId
            First: NodeId
            Last: NodeId
            P: Position
            Q: Position
            Direction: Vec3<1>
            Length: float<m>
            Box: Bounds
        }

    let private lower a b = Vector.make (min a.X b.X) (min a.Y b.Y) (min a.Z b.Z)
    let private upper a b = Vector.make (max a.X b.X) (max a.Y b.Y) (max a.Z b.Z)

    let private segment (points: Dictionary<NodeId, Position>) (id, first, last) =
        let p, q = points[first], points[last]
        let delta = Vector.sub q p
        let len = Vector.norm delta

        {
            Id = id
            First = first
            Last = last
            P = p
            Q = q
            Length = len
            Direction = Vector.scale (1. / len) delta
            Box = { Low = lower p q; High = upper p q }
        }

    let private touches a b =
        let before p q = p.X <= q.X + eps && p.Y <= q.Y + eps && p.Z <= q.Z + eps
        before a.Low b.High && before b.Low a.High

    // Дерево ограничивающих параллелепипедов только для наклонных стержней.
    // Медиана центров вдоль самой протяжённой оси даёт сбалансированное разбиение.
    type private Tree =
        | Leaf of Segment array
        | Branch of Bounds * Tree * Tree

    let rec private build (items: Segment array) =
        if items.Length <= 8 then
            Leaf items
        else
            let outer =
                items
                |> Array.fold
                    (fun box s -> { Low = lower box.Low s.Box.Low; High = upper box.High s.Box.High })
                    items[0].Box

            let d = Vector.sub outer.High outer.Low

            let coord p =
                if d.X >= d.Y && d.X >= d.Z then p.X
                elif d.Y >= d.Z then p.Y
                else p.Z

            items |> Array.sortInPlaceBy (fun s -> coord s.P + coord s.Q)
            let left, right = Array.splitAt (items.Length / 2) items
            Branch(outer, build left, build right)

    let rec private visit box check tree =
        match tree with
        | Leaf items ->
            for s in items do
                if touches box s.Box then
                    check s
        | Branch(bounds, left, right) ->
            if touches box bounds then
                visit box check left
                visit box check right

    let private inside s distance = distance > eps && distance < s.Length - eps
    let private along s p = Vector.dot (Vector.sub p s.P) s.Direction
    let private onLine s p = Vector.norm (Vector.cross (Vector.sub p s.P) s.Direction) <= eps

    let private overlap a b =
        let longer, shorter = if a.Length >= b.Length then a, b else b, a

        if onLine longer shorter.P && onLine longer shorter.Q then
            let u, v = along longer shorter.P, along longer shorter.Q
            min longer.Length (max u v) - max 0.<m> (min u v) > eps
        else
            false

    let private crossing a b =
        if a.First = b.First || a.First = b.Last || a.Last = b.First || a.Last = b.Last then
            false
        else
            // Общая нормаль даёт кратчайшее расстояние между прямыми.
            // Знак и длина проекций вдоль осей оставляют только внутренние точки отрезков.
            let normal = Vector.cross a.Direction b.Direction
            let sine = Vector.norm normal

            if sine = 0. then
                false
            else
                let n = Vector.scale (1. / sine) normal
                let offset = Vector.sub b.P a.P
                let coordinate axis = Vector.dot (Vector.cross offset axis) n / sine

                abs (Vector.dot offset n) <= eps
                && inside a (coordinate b.Direction)
                && inside b (coordinate a.Direction)

    let check (nodes: Map<NodeId, Position>) axial inclined error =
        let points = Dictionary<NodeId, Position>(nodes)
        let make = segment points
        let diagonals = Array.map make inclined
        let tree = build diagonals

        for KeyValue(NodeId n as key, p) in points do
            visit
                { Low = p; High = p }
                (fun s ->
                    if key <> s.First && key <> s.Last && inside s (along s p) && onLine s p then
                        let (ElementId e) = s.Id
                        error "interior_node" $"Узел {n} внутри КЭ {e} не является его концом.")
                tree

        let pairs skipEarlier bar =
            visit
                bar.Box
                (fun s ->
                    if not skipEarlier || bar.Id < s.Id then
                        let (ElementId i), (ElementId j) = min bar.Id s.Id, max bar.Id s.Id

                        if overlap bar s then
                            error "overlap" $"КЭ {i} и {j} наложены на одной оси."
                        elif crossing bar s then
                            error "crossing" $"КЭ {i} и {j} пересекаются без общего узла.")
                tree

        for item in diagonals do
            pairs true item

        for group in axial do
            for ids in group do
                pairs false (make ids)
