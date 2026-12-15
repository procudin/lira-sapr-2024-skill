namespace Lira

open System

type Member = { Start: NodeId; Finish: NodeId; Length: float<m>; Basis: Basis; Angle: float<deg> }
type Release = { Member: ElementId; AtEnd: bool; Rotation: Axis }
type Support = { Translation: bool * bool * bool; Rotation: bool * bool * bool }

type FrameGeometry =
    {
        Points: Map<NodeId, Position>
        Members: Map<ElementId, Member>
        Supports: Map<NodeId, Support>
        Releases: Release array
    }

type Application =
    | AtNode of NodeId
    | OnMember of ElementId

type Applied = { Target: Application; Origin: Position; Action: Wrench }
type LocalCut = { Axial: float<kN>; ShearY: float<kN>; ShearZ: float<kN>; Moment: Vec3<kN m> }

module Statics =
    let globalAxes = { Ex = Vector.make 1. 0. 0.; Ey = Vector.make 0. 1. 0.; Ez = Vector.make 0. 0. 1. }

    let direction basis =
        function
        | Axis.X -> basis.Ex
        | Axis.Y -> basis.Ey
        | Axis.Z -> basis.Ez

    let axes (p: Position) (q: Position) (angle: float<deg>) =
        let v = Vector.sub q p
        let length = Vector.norm v
        require (length > 0.<m> && Double.IsFinite(float length)) "Стержень нулевой или недопустимой длины."
        let x = Vector.scale (1. / length) v
        let horizontal = sqrt (x.X * x.X + x.Y * x.Y)
        review (horizontal = 0. || horizontal > 1e-6) "Почти вертикальный стержень. Проверьте местные оси."

        let y =
            if horizontal = 0. then
                Vector.make 0. -1. 0.
            else
                Vector.cross globalAxes.Ez x |> Vector.scale (1. / horizontal)

        let z = Vector.cross x y
        let radians = angle * (Math.PI / 180.<deg>)
        let c, s = cos radians, sin radians

        length,
        {
            Ex = x
            Ey = Vector.add (Vector.scale c y) (Vector.scale s z)
            Ez = Vector.add (Vector.scale -s y) (Vector.scale c z)
        }

    let memberOf (points: Map<NodeId, Position>) a b angle =
        let length, basis = axes points[a] points[b] angle
        { Start = a; Finish = b; Length = length; Basis = basis; Angle = angle }

    let rotate basis (v: Vec3<'u>) = Rotation.apply basis v

    let zero = { Force = Vector.make 0.<kN> 0.<kN> 0.<kN>; Moment = Vector.make 0.<kN m> 0.<kN m> 0.<kN m> }
    let scale k (w: Wrench) = { Force = Vector.scale k w.Force; Moment = Vector.scale k w.Moment }

    let inline private totals force moment (data: Wrench array) =
        {
            Force =
                Vector.make
                    (Accurate.sumBy (fun (w: Wrench) -> force w.Force.X) data)
                    (Accurate.sumBy (fun (w: Wrench) -> force w.Force.Y) data)
                    (Accurate.sumBy (fun (w: Wrench) -> force w.Force.Z) data)
            Moment =
                Vector.make
                    (Accurate.sumBy (fun (w: Wrench) -> moment w.Moment.X) data)
                    (Accurate.sumBy (fun (w: Wrench) -> moment w.Moment.Y) data)
                    (Accurate.sumBy (fun (w: Wrench) -> moment w.Moment.Z) data)
        }

    let internal sumArray data = totals id id data
    let internal sumAbs data = totals abs abs data
    let sum (data: Wrench seq) = data |> Array.ofSeq |> sumArray

    let transfer (offset: Position) (w: Wrench) = { w with Moment = Vector.add w.Moment (Vector.cross offset w.Force) }

    // Усилие узла на стержень в глобальных осях по локальным компонентам сечения.
    let endAction basis atEnd (cut: LocalCut) =
        {
            Force = Vector.make -cut.Axial cut.ShearY cut.ShearZ |> rotate basis
            Moment = rotate basis cut.Moment
        }
        |> scale (if atEnd then -1. else 1.)

    let values (w: Wrench) =
        [|
            float w.Force.X
            float w.Force.Y
            float w.Force.Z
            float w.Moment.X
            float w.Moment.Y
            float w.Moment.Z
        |]

    let components = [| "FX"; "FY"; "FZ"; "MX"; "MY"; "MZ" |]

    let maxAbs (w: Wrench) (v: Wrench) =
        let largest a b = Vector.make (max (abs a.X) (abs b.X)) (max (abs a.Y) (abs b.Y)) (max (abs a.Z) (abs b.Z))
        { Force = largest w.Force v.Force; Moment = largest w.Moment v.Moment }

    let select locked (support: Support) (w: Wrench) =
        let project (a, b, c) v =
            let keep key x = if key = locked then x else 0.0<_>
            Vector.make (keep a v.X) (keep b v.Y) (keep c v.Z)

        { Force = project support.Translation w.Force; Moment = project support.Rotation w.Moment }

module FrameLoads =
    /// Декодирование записи решателя с явной размерностью значений и привязок.
    let decode (row: LoadRow) =
        let id = ElementId row.Target
        let frame = if row.Code < 10 then Frame.Local else Frame.Global
        let dir = Direction.ofCode row.Direction

        let concentrated v =
            match dir with
            | Direction.Force a -> Concentrated.Force(a, v * 1.<tf>)
            | Direction.Moment a -> Concentrated.Moment(a, v * 1.<tf m>)

        match row.Code, row.Values with
        | 0, [| p; 0. |] -> Load.Node(NodeId row.Target, concentrated p)
        | 0, _ -> raise (NeedsReview $"Нестандартная узловая нагрузка на узел {row.Target}.")
        | (5 | 15), [| p; x; 0.; 0. |] -> Load.Point(id, frame, concentrated p, x * 1.<m>)
        | (6 | 16), [| q; 0.; 0.; 0. |] ->
            let distributed =
                match dir with
                | Direction.Force a -> Distributed.Force(a, q * 1.<tf / m>)
                | Direction.Moment a -> Distributed.Moment(a, q * 1.<tf m / m>)

            Load.Uniform(id, frame, distributed)
        | (7 | 17), [| q; x; r; y |] ->
            match dir with
            | Direction.Force a -> Load.Trapezoid(id, frame, a, x * 1.<m>, y * 1.<m>, q * 1.<tf / m>, r * 1.<tf / m>)
            | _ -> reject $"Проверьте участок трапеции КЭ {row.Target}."
        | _ -> raise (NeedsReview $"Неподдерживаемый тип нагрузки {row.Code} или набор параметров.")

    // Входной положительной нагрузке соответствует действие против заданной оси.
    let private force basis =
        function
        | Concentrated.Force(a, p) ->
            { Statics.zero with Force = Vector.scale (-Units.gravity * p) (Statics.direction basis a) }
        | Concentrated.Moment(a, p) ->
            { Statics.zero with Moment = Vector.scale (-Units.gravity * p) (Statics.direction basis a) }

    let resolve (geometry: FrameGeometry) (row: LoadRow) warn =
        let bar (ElementId n as id) frame =
            let item = geometry.Members.TryFind id |> expect $"Нет стержня {n}."

            let basis =
                if frame = Frame.Global then
                    Statics.globalAxes
                else
                    let x = item.Basis.Ex

                    let proven =
                        (x.Z = 0. && (row.Direction = 2 || row.Direction = 3))
                        || (x.X <> 0. && x.Y = 0. && row.Direction = 3)

                    if row.Code <> 5 || not proven then
                        warn $"КЭ {n}. Этот тип местной нагрузки не проверен на выгрузке ЛИРЫ."

                    item.Basis

            if row.Direction > 3 then
                warn $"КЭ {n}. Для момента на стержне сверьте знаки и единицы вручную."

            let applied load distance =
                let action = force basis load |> Statics.transfer (Vector.scale distance item.Basis.Ex)
                { Target = OnMember id; Origin = geometry.Points[item.Start]; Action = action }

            item.Length, applied

        match decode row with
        | Load.Node(node, p) ->
            let origin = geometry.Points.TryFind node |> expect $"Нет узла {row.Target}."
            [| { Target = AtNode node; Origin = origin; Action = force Statics.globalAxes p } |]
        | Load.Point(id, frame, p, x) ->
            let length, applied = bar id frame
            require (0.<m> <= x && x <= length) $"Привязка силы вне стержня {row.Target}."
            review (0.<m> < x && x < length) "Сила на самом конце стержня требует сверки с узловыми нагрузками."
            [| applied p x |]
        | Load.Uniform(id, frame, q) ->
            let length, applied = bar id frame

            let resultant =
                match q with
                | Distributed.Force(a, v) -> Concentrated.Force(a, v * length)
                | Distributed.Moment(a, v) -> Concentrated.Moment(a, v * length)

            [| applied resultant (length / 2.) |]
        | Load.Trapezoid(id, frame, a, x, y, q, r) ->
            let length, applied = bar id frame
            require (0.<m> <= x && x < y && y <= length) $"Проверьте участок трапеции КЭ {row.Target}."
            // Два треугольника сохраняют пару и при нулевой суммарной силе.
            let span = y - x

            [|
                applied (Concentrated.Force(a, q * span / 2.)) (x + span / 3.)
                applied (Concentrated.Force(a, r * span / 2.)) (y - span / 3.)
            |]
        | Load.PlatePoint _
        | Load.Pressure _ -> reject "Требуются нагрузки на стержни."
