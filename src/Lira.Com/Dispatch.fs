namespace Lira.Com

open System.Runtime.InteropServices

// Узкая проекция disp-интерфейсов из библиотеки типов LIRA-FEM 2024 R2.3.
// Нужные DISPIDs задаются явно. Индекс документа и временной таблицы начинается с нуля.
[<ComImport; Guid("47d36144-c106-4ab0-957e-b8684ee23127"); InterfaceType(ComInterfaceType.InterfaceIsIDispatch)>]
type internal IUnits =
    [<DispId(1)>]
    abstract Geometry: int

    [<DispId(2)>]
    abstract Sections: int

    [<DispId(3)>]
    abstract Loads1: int

    [<DispId(8)>]
    abstract Displacements: int

    [<DispId(11)>]
    abstract Forces1: int

    [<DispId(12)>]
    abstract Forces2: int

[<ComImport; Guid("b2ab82d6-fdaf-4d75-b349-1ced429b0350"); InterfaceType(ComInterfaceType.InterfaceIsIDispatch)>]
type internal ITable =
    [<DispId(2)>]
    abstract Name: string

    [<DispId(4)>]
    abstract GetParameters: [<In; Out>] parameters: byref<obj | null> -> unit

    [<DispId(10)>]
    abstract SetContents: data: obj -> unit

    [<DispId(11)>]
    abstract GetContents: [<In; Out>] data: byref<obj | null> -> unit

    [<DispId(17)>]
    abstract Apply: [<In; Out>] errors: byref<string | null> -> bool

    [<DispId(18)>]
    abstract RefillFromModel: unit -> unit

[<ComImport; Guid("3c209868-05e4-4f0a-9932-2384a9b36e9a"); InterfaceType(ComInterfaceType.InterfaceIsIDispatch)>]
type internal ITables =
    [<DispId(11)>]
    abstract CreateNewItem: kind: int * pars: (obj | null) * part: int * name: string * pos: int -> ITable

    [<DispId(13)>]
    abstract ItemCount: int

    [<DispId(14)>]
    abstract Item: int -> ITable with get

    [<DispId(15)>]
    abstract Delete: int -> unit

[<ComImport; Guid("e269b341-ede6-4cb0-a816-62b800e4bbe0"); InterfaceType(ComInterfaceType.InterfaceIsIDispatch)>]
type internal IDoc =
    [<DispId(2)>]
    abstract Title: string

    [<DispId(3)>]
    abstract SystemLabel: int

    [<DispId(4)>]
    abstract Description: string | null with get, set

    [<DispId(6)>]
    abstract IsModified: unit -> bool

    [<DispId(7)>]
    abstract Save: bool -> unit

    [<DispId(8)>]
    abstract SaveAs: string * bool -> unit

    [<DispId(9)>]
    abstract PathName: string | null

    [<DispId(10)>]
    abstract Close: unit -> unit

    [<DispId(11)>]
    abstract Select: obj * int -> string | null

    [<DispId(12)>]
    abstract Unselect: obj * int -> string | null

    [<DispId(14)>]
    abstract AllTables: ITables

    [<DispId(15)>]
    abstract LoadsValsType: int

    [<DispId(16)>]
    abstract SetGenerateCsvTables: bool * obj -> unit

    [<DispId(17)>]
    abstract GetGenerateCsvTables: [<In; Out>] tables: byref<obj | null> -> bool

    [<DispId(18)>]
    abstract CurrentLoadCase: int with get, set

    [<DispId(19)>]
    abstract SetDeadWeightLoad: int * single -> string | null

[<ComImport; Guid("9050a07a-cda4-4d7f-91c2-649df43f0e2c"); InterfaceType(ComInterfaceType.InterfaceIsIDispatch)>]
type internal IApp =
    [<DispId(1)>]
    abstract OpenDocument:
        path: string * restore: bool * silent: bool * [<In; Out>] messages: byref<string | null> -> IDoc

    [<DispId(2)>]
    abstract CreateNewDocument: string * int * string * int -> IDoc

    [<DispId(3)>]
    abstract DocumentCount: int

    [<DispId(4)>]
    abstract Document: int -> IDoc with get

    [<DispId(5)>]
    abstract ActiveDocument: IDoc | null

    [<DispId(6)>]
    abstract StartCmd: int -> unit

    [<DispId(7)>]
    abstract MeasurementUnits: IUnits

    [<DispId(8)>]
    abstract StartAnalysis: string -> bool

    [<DispId(11)>]
    abstract StartZip: string * string * int -> unit

    [<DispId(14)>]
    abstract ImportFile: string * string -> IDoc

    [<DispId(100)>]
    abstract UnLock: unit -> unit
