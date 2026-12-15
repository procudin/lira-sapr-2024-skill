namespace Lira

open System
open System.Globalization
open System.Text.RegularExpressions

/// Ошибка проверяемого входа или отказ внешней программы.
exception Rejected of message: string
/// Проверка неприменима к данным. Не выдавать «ok» или нулевой ответ.
exception NeedsReview of message: string
/// Явное отсутствие необязательной таблицы. Ошибки чтения и очистки остаются фатальными.
exception TableUnavailable of message: string

[<AutoOpen>]
module Guard =
    let reject text = raise (Rejected text)

    let require condition message =
        if not condition then
            reject message

    let review condition message =
        if not condition then
            raise (NeedsReview message)

    let expect message =
        function
        | Some value -> value
        | None -> reject message

    let nonNull message (x: 'a | null) =
        match x with
        | null -> reject message
        | value -> value

    let inv = CultureInfo.InvariantCulture

    let finite name x =
        if not (Double.IsFinite x) then
            reject $"Неконечное число в {name}."

        x

    let number (value: string) =
        match Double.TryParse(value, NumberStyles.Float, inv) with
        | true, x -> finite value x
        | _ -> reject $"Ожидалось число с десятичной точкой, получено «{value}»."

    let intText (value: string) =
        match Int32.TryParse(value, NumberStyles.Integer, inv) with
        | true, n -> n
        | _ -> reject $"Ожидалось целое число, получено «{value}»."

    let positiveId name (text: string) =
        require (Regex.IsMatch(text, "^[1-9][0-9]*$")) $"Неверный номер {name} «{text}»."
        intText text

    let close (absolute: float<'u>) relative (a: float<'u>) (b: float<'u>) =
        Double.IsFinite(float a)
        && Double.IsFinite(float b)
        && abs (a - b) <= max absolute (relative * max (abs a) (abs b))

    let errorText (ex: exn) =
        match ex with
        | Rejected msg
        | NeedsReview msg
        | TableUnavailable msg -> msg
        | _ -> ex.GetBaseException().Message

[<Measure>]
type m

[<Measure>]
type mm

[<Measure>]
type cm

[<Measure>]
type kN

[<Measure>]
type tf

[<Measure>]
type MPa

[<Measure>]
type deg

module Units =
    let gravityExact = 9.80665M<kN / tf>
    let gravity = float (gravityExact / 1M<kN / tf>) * 1.<kN / tf>

    let metres =
        function
        | 0 -> 1.0<m>
        | 1 -> 0.01<m>
        | 2 -> 0.001<m>
        | n -> reject $"Неподдерживаемая единица длины {n}."

[<Struct>]
type NodeId = NodeId of int

[<Struct>]
type ElementId = ElementId of int

[<Struct>]
type CaseId = CaseId of int

/// Номер жёсткости в каталоге (таблица 9).
[<Struct>]
type SectionId = SectionId of int

/// Номер расчётного сечения внутри одного стержня.
[<Struct>]
type CutId = CutId of int

[<Struct>]
type InputTable = InputTable of int

[<Struct>]
type NativeDoc = NativeDoc of int

[<Struct>]
type CsvTable = CsvTable of int

[<Struct>]
type Vec3<[<Measure>] 'u> = { X: float<'u>; Y: float<'u>; Z: float<'u> }

type Position = Vec3<m>

[<Struct>]
type Wrench = { Force: Vec3<kN>; Moment: Vec3<kN m> }

module Vector =
    let inline make x y z = { X = x; Y = y; Z = z }
    let inline map f a = make (f a.X) (f a.Y) (f a.Z)
    let inline add a b = make (a.X + b.X) (a.Y + b.Y) (a.Z + b.Z)
    let inline sub a b = make (a.X - b.X) (a.Y - b.Y) (a.Z - b.Z)
    let inline scale k a = make (k * a.X) (k * a.Y) (k * a.Z)
    let inline dot a b = a.X * b.X + a.Y * b.Y + a.Z * b.Z
    let inline cross a b = make (a.Y * b.Z - a.Z * b.Y) (a.Z * b.X - a.X * b.Z) (a.X * b.Y - a.Y * b.X)
    let inline norm a = sqrt (dot a a)
    let inline distance a b = norm (sub a b)
    let inline values a = [| a.X; a.Y; a.Z |]

/// Суммирование через неперекрывающиеся частичные суммы, в том числе при смене знаков.
module Accurate =
    // FastTwoSum. Сначала большее по модулю число, чтобы восстановить остаток округления.
    let inline private split (x: float<'u>) (y: float<'u>) =
        let struct (a, b) = if abs x < abs y then struct (y, x) else struct (x, y)
        let hi = a + b
        struct (hi, b - (hi - a))

    let inline private finish (result: float<'u>) =
        require (Double.IsFinite(float result)) "Переполнение суммы."
        result

    // Те же частичные суммы, что и в sum, от меньших к большим.
    // При нулевом остатке дополнительное сложение меняет максимум знак нуля.
    let internal three (a: float<'u>) b c =
        let struct (ab, lo) = split b a
        let struct (c', lo1) = split c lo
        let struct (hi, lo2) = split c' ab
        finish (((0.0<_> + lo1) + lo2) + hi)

    let private add (parts: ResizeArray<float<'u>>) value =
        let mutable x = value
        let mutable n = 0

        for i = 0 to parts.Count - 1 do
            let struct (hi, lo) = split x parts[i]

            if lo <> 0.0<_> then
                parts[n] <- lo
                n <- n + 1

            x <- hi

        parts.RemoveRange(n, parts.Count - n)
        parts.Add x

    let private total (parts: ResizeArray<float<'u>>) =
        let mutable result = 0.0<_>

        for part in parts do
            result <- result + part

        finish result

    let sum (values: seq<float<'u>>) =
        let parts = ResizeArray<float<'u>>()

        for v in values do
            add parts v

        total parts

    // Пока суммы точны, в разложении только одно число. Буфер понадобится при первом ненулевом остатке.
    let rec private accumulate (project: 'a -> float<'u>) (values: 'a array) index high =
        if index = values.Length then
            finish (0.0<_> + high)
        else
            let struct (hi, lo) = split (project values[index]) high

            if lo = 0.0<_> then
                accumulate project values (index + 1) hi
            else
                let parts = ResizeArray<float<'u>>()
                parts.Add lo
                parts.Add hi

                for i = index + 1 to values.Length - 1 do
                    add parts (project values[i])

                total parts

    /// У концов стержня и в коротких сочетаниях промежуточный буфер не нужен.
    let internal sumBy (project: 'a -> float<'u>) (values: 'a array) =
        match values.Length with
        | 0 -> 0.0<_>
        | 1 -> finish (0.0<_> + project values[0])
        | 2 ->
            let struct (hi, lo) = split (project values[1]) (project values[0])
            finish ((0.0<_> + lo) + hi)
        | 3 -> three (project values[0]) (project values[1]) (project values[2])
        | _ -> accumulate project values 1 (project values[0])

type Measurements = { Geometry: int; Sections: int; Displacements: int; Force: int; ForceLength: int; Loads: int }

/// Пустая ячейка шарнира и шарнир с нулевой жёсткостью имеют разный смысл.
[<RequireQualifiedAccess>]
type Cell =
    | Empty
    | Text of string
    | Integer of int
    | Real of float

module Cell =
    let private forbidden = [| '\t'; '\r'; '\n'; '\000' |]

    let text =
        function
        | Cell.Empty -> ""
        | Cell.Text s ->
            require (s.IndexOfAny forbidden < 0) "Запрещённый символ в ячейке таблицы."
            s
        | Cell.Integer i -> string i
        | Cell.Real f -> (finite "таблице" f).ToString("G", inv)

    let int =
        function
        | Cell.Integer n -> n
        | other -> intText (text other)

    let real =
        function
        | Cell.Real f -> finite "таблице" f
        | Cell.Integer n -> float n
        | other -> number ((text other).Replace(',', '.'))

    let blank =
        function
        | Cell.Empty
        | Cell.Text "" -> true
        | _ -> false

type Rows = Cell array array

type Topology = { System: int; Nodes: Map<NodeId, Position>; Elements: Map<ElementId, int * NodeId array> }

type Combination = { Name: string; Factors: float array }
