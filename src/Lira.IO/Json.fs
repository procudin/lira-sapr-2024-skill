namespace Lira.IO

open System
open System.IO
open System.Text
open System.Text.Json
open System.Collections.Generic
open System.Text.Encodings.Web
open Lira

/// Значения на границе JSON. Сохраняем порядок ключей и различаем целые, вещественные и bool.
type Json =
    | Obj of (string * Json) list
    | Arr of Json array
    | Str of string
    | Int of int
    | Long of int64
    | Num of float
    | Bool of bool
    | Null

    member this.Item
        with get (key: string) =
            match this with
            | Obj pairs ->
                pairs
                |> List.tryPick (fun (k, v) -> if k = key then Some v else None)
                |> expect $"Отсутствует поле {key}."
            | _ -> reject $"Ожидался объект с полем {key}."

[<RequireQualifiedAccess>]
module J =
    let private depth = 96

    let rec private convert (item: JsonElement) =
        match item.ValueKind with
        | JsonValueKind.Null -> Null
        | JsonValueKind.True -> Bool true
        | JsonValueKind.False -> Bool false
        | JsonValueKind.String -> Str(item.GetString() |> nonNull "Пустая строка JSON.")
        | JsonValueKind.Number ->
            match item.TryGetInt32(), item.TryGetInt64() with
            | (true, i), _ -> Int i
            | _, (true, i) -> Long i
            | _ -> Num(finite "JSON" (item.GetDouble()))
        | JsonValueKind.Array -> Arr [| for e in item.EnumerateArray() -> convert e |]
        | JsonValueKind.Object ->
            let keys = HashSet<string>(StringComparer.Ordinal)

            Obj
                [
                    for p in item.EnumerateObject() do
                        require (keys.Add p.Name) $"Дубликат ключа {p.Name}."
                        yield p.Name, convert p.Value
                ]
        | _ -> reject "Недопустимый элемент JSON."

    let parse (text: string) =
        use document = JsonDocument.Parse(text, JsonDocumentOptions(MaxDepth = depth))
        convert document.RootElement

    let read path =
        try
            File.ReadAllText(path, UTF8Encoding(false, true)) |> parse
        with :? JsonException as ex ->
            reject $"Неверный JSON в {path}. {ex.Message}"

    let private write (writer: Utf8JsonWriter) json =
        let rec emit value =
            match value with
            | Null -> writer.WriteNullValue()
            | Int i -> writer.WriteNumberValue(i)
            | Long i -> writer.WriteNumberValue(i)
            | Num n -> writer.WriteNumberValue(finite "результате" n)
            | Bool b -> writer.WriteBooleanValue(b)
            | Str s -> writer.WriteStringValue(s)
            | Arr items ->
                writer.WriteStartArray()

                for v in items do
                    emit v

                writer.WriteEndArray()
            | Obj pairs ->
                writer.WriteStartObject()
                let keys = HashSet<string>(StringComparer.Ordinal)

                for key, v in pairs do
                    require (keys.Add key) $"Повтор при записи ключа {key}."
                    writer.WritePropertyName key
                    emit v

                writer.WriteEndObject()

        emit json
        writer.Flush()

    let private options =
        JsonWriterOptions(Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping, MaxDepth = depth)

    let encode json =
        use stream = new MemoryStream()
        use writer = new Utf8JsonWriter(stream, options)
        write writer json
        Encoding.UTF8.GetString(stream.GetBuffer(), 0, int stream.Length)

    let save path value =
        use output = File.Open(path, FileMode.CreateNew, FileAccess.Write, FileShare.None)
        use writer = new Utf8JsonWriter(output, options)
        write writer value

    let atomic path value =
        let tmp = path + "." + Guid.NewGuid().ToString("N") + ".tmp"
        save tmp value
        File.Move(tmp, path, true)

    let props =
        function
        | Obj p -> p
        | _ -> reject "Ожидается объект JSON."

    let keys value = props value |> List.map fst
    let tryGet key value = props value |> List.tryPick (fun (k, x) -> if k = key then Some x else None)
    let has key value = tryGet key value |> Option.isSome
    let get key (value: Json) = value[key]
    let fallback key other value = tryGet key value |> Option.defaultValue other
    let remove keys value = props value |> List.filter (fun (key, _) -> not (List.contains key keys)) |> Obj

    let update fields value =
        let keep = remove (List.map fst fields) value
        Obj(props keep @ fields)

    let set key field value = update [ key, field ] value

    let fields required optional value =
        let actual = keys value |> Set.ofList
        let extra = actual - Set.ofList (required @ optional)
        let missing = Set.ofList required - actual
        let show = String.concat ", "
        require (extra.IsEmpty && missing.IsEmpty) $"Лишние ключи [{show extra}], отсутствуют [{show missing}]."

    let asString =
        function
        | Str s -> s
        | _ -> reject "Ожидалась строка JSON."

    let asInt =
        function
        | Int n -> n
        | _ -> reject "Ожидалось целое число JSON."

    let asArray =
        function
        | Arr a -> a
        | _ -> reject "Ожидался массив JSON."

    let asBool =
        function
        | Bool b -> b
        | _ -> reject "Ожидалось логическое значение."

    let asNum =
        function
        | Int n -> float n
        | Long n -> float n
        | Num f -> finite "JSON" f
        | _ -> reject "Ожидалось число JSON."

    let intIn name lo hi =
        function
        | Int n when lo <= n && n <= hi -> n
        | _ -> reject $"Поле {name} требует целого числа от {lo} до {hi}."

    let id name = intIn name 1 Int32.MaxValue

    let numIn name lo hi value =
        let error = $"{name} вне диапазона или не число JSON."

        let x =
            match value with
            | Int n -> float n
            | Long n -> float n
            | Num n -> n
            | _ -> reject error

        require (lo <= x && x <= hi) error
        x

    let num name = numIn name -1e10 1e10
    let str key value = get key value |> asString
    let int key value = get key value |> asInt
    let array key value = get key value |> asArray
    let boolean key value = get key value |> asBool
    let count key value = (array key value).Length
    let list f items = items |> Seq.map f |> Seq.toArray |> Arr
    let ints items = list Int items
    let nums items = list Num items
    let strings items = list Str items
    let empty = Arr [||]

    let optional f =
        function
        | Some x -> f x
        | None -> Null

    let cell =
        function
        | Cell.Empty -> Null
        | Cell.Text s -> Str s
        | Cell.Integer n -> Int n
        | Cell.Real f -> Num f

    let rows (items: Rows) = list (list cell) items

    let toCell =
        function
        | Null -> Cell.Empty
        | Str s -> Cell.Text s
        | Int i -> Cell.Integer i
        | Num n -> Cell.Real n
        | _ -> reject "Ячейка должна содержать число, строку или null."

    let toRows value = asArray value |> Array.map (asArray >> Array.map toCell)

    let units (u: Measurements) =
        Obj
            [
                "geometry", Int u.Geometry
                "sections", Int u.Sections
                "displacements", Int u.Displacements
                "force", Int u.Force
                "forceLength", Int u.ForceLength
                "loads", Int u.Loads
            ]

    let rec equal a b =
        match a, b with
        | (Int _ | Num _), (Int _ | Num _) -> asNum a = asNum b
        | Arr x, Arr y -> x.Length = y.Length && Array.forall2 equal x y
        | Obj x, Obj y ->
            x.Length = y.Length
            && List.forall (fun (key, v) -> tryGet key b |> Option.exists (equal v)) x
        | _ -> a = b
