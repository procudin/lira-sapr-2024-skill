namespace Lira

open System

[<RequireQualifiedAccess>]
type Axis =
    | X
    | Y
    | Z

[<RequireQualifiedAccess>]
type Frame =
    | Global
    | Local

[<RequireQualifiedAccess>]
type Direction =
    | Force of Axis
    | Moment of Axis

module Direction =
    let code =
        function
        | Direction.Force Axis.X -> 1
        | Direction.Force Axis.Y -> 2
        | Direction.Force Axis.Z -> 3
        | Direction.Moment Axis.X -> 4
        | Direction.Moment Axis.Y -> 5
        | Direction.Moment Axis.Z -> 6

    let name =
        function
        | Direction.Force a -> string a
        | Direction.Moment a -> "M" + string a

    let parse =
        function
        | "X" -> Direction.Force Axis.X
        | "Y" -> Direction.Force Axis.Y
        | "Z" -> Direction.Force Axis.Z
        | "MX" -> Direction.Moment Axis.X
        | "MY" -> Direction.Moment Axis.Y
        | "MZ" -> Direction.Moment Axis.Z
        | _ -> reject "Ось должна быть X, Y, Z, MX, MY или MZ."

    let ofCode =
        function
        | 1 -> Direction.Force Axis.X
        | 2 -> Direction.Force Axis.Y
        | 3 -> Direction.Force Axis.Z
        | 4 -> Direction.Moment Axis.X
        | 5 -> Direction.Moment Axis.Y
        | 6 -> Direction.Moment Axis.Z
        | n -> reject $"Неизвестный код направления {n}."

    let check system direction =
        let axis = name direction

        match system, direction with
        | 2, (Direction.Force(Axis.X | Axis.Z) | Direction.Moment Axis.Y) -> ()
        | 2, _ -> reject $"Направление {axis} вне плоскости XZ для схемы 2."
        | 3, (Direction.Force Axis.Z | Direction.Moment(Axis.X | Axis.Y)) -> ()
        | 3, _ -> reject $"Направление {axis} вне степеней свободы плиты."
        | _ -> ()

/// В текстовом формате единица силы — тс. Длины и привязки остаются в метрах.
[<RequireQualifiedAccess>]
type Concentrated =
    | Force of Axis * float<tf>
    | Moment of Axis * float<tf m>

[<RequireQualifiedAccess>]
type Distributed =
    | Force of Axis * float<tf / m>
    | Moment of Axis * float<tf m / m>

[<RequireQualifiedAccess>]
type Load =
    | Node of NodeId * Concentrated
    | Point of ElementId * Frame * Concentrated * at: float<m>
    | Uniform of ElementId * Frame * Distributed
    | Trapezoid of
        ElementId *
        Frame *
        Axis *
        startX: float<m> *
        endX: float<m> *
        left: float<tf / m> *
        right: float<tf / m>
    | Pressure of ElementId * float<tf / m^2>
    | PlatePoint of ElementId * float<tf> * x: float<m> * y: float<m>

type Case = { Id: CaseId; Name: string; Loads: Load array }

[<RequireQualifiedAccess>]
type Duration =
    | P
    | Pl1
    | Pl
    | Pt1
    | Pt2
    | Pt

module Duration =
    let all = [ Duration.P; Duration.Pl1; Duration.Pl; Duration.Pt1; Duration.Pt2; Duration.Pt ]

    let code =
        function
        | Duration.P -> 0
        | Duration.Pl1
        | Duration.Pl -> 1
        | _ -> 2

    let label =
        function
        | Duration.P -> "Постоянное ( P)"
        | Duration.Pl1 -> "Длит. доминир.1 ( Pl1)"
        | Duration.Pl -> "Длит. прочие ( Pl)"
        | Duration.Pt1 -> "Кратк. доминир.1 ( Pt1)"
        | Duration.Pt2 -> "Кратк. доминир.2 ( Pt2)"
        | Duration.Pt -> "Кратк. прочие ( Pt)"

    let parse text =
        all
        |> List.tryFind (fun kind -> string kind = text)
        |> expect $"Неизвестный вид РСУ {text}."

type Rsu =
    {
        Kind: Duration
        Sign: bool
        Group: int
        Gamma: float
        LongTerm: float
        Factors: float array
    }

    member r.Row =
        Array.append
            [|
                float (Duration.code r.Kind)
                0.
                (if r.Sign then 1. else 0.)
                float r.Group
                0.
                0.
                0.
                r.Gamma
                r.LongTerm
            |]
            r.Factors

type LoadMode =
    | Extend
    | ReplaceAll

type Plan = { Mode: LoadMode; Cases: Case array; Rsu: Rsu array; Rsn: Combination array }

/// Поля документов 6 и 7 после раскрытия ссылок. Сохраняются также исходные записи собственного веса.
type LoadRow = { Target: int; Code: int; Direction: int; Case: CaseId; Values: float array }

module Load =
    let private concentrated =
        function
        | Concentrated.Force(axis, v) -> Direction.Force axis, float v
        | Concentrated.Moment(axis, v) -> Direction.Moment axis, float v

    let private distributed =
        function
        | Distributed.Force(axis, v) -> Direction.Force axis, float v
        | Distributed.Moment(axis, v) -> Direction.Moment axis, float v

    let row caseId load =
        let make target frame code direction values =
            {
                Target = target
                Case = caseId
                Code = (if frame = Frame.Local then code - 10 else code)
                Direction = Direction.code direction
                Values = values
            }

        match load with
        | Load.Node(NodeId n, f) ->
            let dir, v = concentrated f
            make n Frame.Global 0 dir [| v; 0. |]
        | Load.Point(ElementId e, s, f, a) ->
            let dir, v = concentrated f
            make e s 15 dir [| v; float a; 0.; 0. |]
        | Load.Uniform(ElementId e, s, q) ->
            let dir, v = distributed q
            make e s 16 dir [| v; 0.; 0.; 0. |]
        | Load.Trapezoid(ElementId e, s, axis, a, b, v, w) ->
            make e s 17 (Direction.Force axis) [| float v; float a; float w; float b |]
        | Load.Pressure(ElementId e, q) -> make e Frame.Global 16 (Direction.Force Axis.Z) [| float q; 0.; 0.; 0. |]
        | Load.PlatePoint(ElementId e, p, x, y) ->
            make e Frame.Global 15 (Direction.Force Axis.Z) [| float p; float x; float y; 0. |]

    let rows plan = plan.Cases |> Array.collect (fun c -> c.Loads |> Array.map (row c.Id))

    let private direction =
        function
        | Load.Node(_, f)
        | Load.Point(_, _, f, _) -> fst (concentrated f)
        | Load.Uniform(_, _, q) -> fst (distributed q)
        | Load.Trapezoid(_, _, axis, _, _, _, _) -> Direction.Force axis
        | Load.Pressure _
        | Load.PlatePoint _ -> Direction.Force Axis.Z

    let checkGeometry (geometry: Topology) load =
        Direction.check geometry.System (direction load)
        let node (NodeId n as key) = geometry.Nodes.TryFind key |> expect $"Нет узла {n}."

        let bar (ElementId n as key) offset =
            match geometry.Elements.TryFind key with
            | Some(10, [| i; j |]) ->
                let length = Vector.distance (node i) (node j)
                require (length > 0.0<m>) $"Нулевая длина стержня {n}."

                require
                    (0.<m> <= offset && offset <= length + 1e-9<m>)
                    $"Привязка вне длины стержня {n} ({float length} м)."
            | _ -> reject $"Для нагрузки требуется стержень КЭ 10 с номером {n}."

        let plate (ElementId n as key) =
            match geometry.Elements.TryFind key with
            | Some(11, [| i; j; h; w |]) -> node i, node j, node h, node w
            | _ -> reject $"Требуется элемент плиты КЭ 11 с номером {n}."

        match load with
        | Load.Node(n, _) -> node n |> ignore
        | Load.Point(n, _, _, a) -> bar n a
        | Load.Uniform(n, _, _) -> bar n 0.0<m>
        | Load.Trapezoid((ElementId id as n), frame, axis, a, b, _, _) ->
            require
                (a >= 0.<m> && b > a && (frame = Frame.Global || axis <> Axis.X))
                $"Проверьте участок трапеции КЭ {id}."

            bar n b
        | Load.Pressure(n, _) -> plate n |> ignore
        | Load.PlatePoint(ElementId n as key, _, x, y) ->
            let a, b, c, d = plate key

            require
                (d.X > a.X
                 && d.Y > a.Y
                 && d.Z = a.Z
                 && b = { a with X = d.X }
                 && c = { a with Y = d.Y })
                $"Нужен прямоугольник с локальными осями X и Y, КЭ {n}."

            require (0.0<m> < x && x < d.X - a.X && 0.0<m> < y && y < d.Y - a.Y) $"Точка должна быть внутри КЭ {n}."
