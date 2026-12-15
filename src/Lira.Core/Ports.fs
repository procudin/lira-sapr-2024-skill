namespace Lira

open System

type Paths = { Work: string; Data: string; Text: string }
type Installation = { ProgId: string; Exe: string; Version: string; Paths: Paths }
type Instance = { Pid: int; Started: string; Window: int64 }

type AnalysisEnd =
    | Finished of code: int
    | Stopped of code: int
    | TimedOut
    | Declined

type AnalysisRun = { Stages: int array; End: AnalysisEnd }

/// Временная таблица существует только в пределах одного вызова Table.
type TableEdit =
    | Read
    | Replace of Rows
    | Transform of (Rows -> Rows)

type IDocument =
    abstract Title: string
    abstract Path: string
    abstract SystemLabel: int
    abstract LoadValues: int
    abstract Description: string with get, set
    abstract Modified: bool
    abstract CurrentCase: CaseId with get, set
    abstract Save: unit -> unit
    abstract SaveAs: string -> unit
    abstract Close: unit -> unit
    abstract Table: InputTable * TableEdit -> Rows
    abstract DeadWeight: factor: float -> string
    abstract Select: nodes: bool * clear: bool * ids: int array -> string
    abstract EnableCsv: CsvTable array -> unit

type ISession =
    abstract Units: Measurements
    abstract Documents: IDocument array
    abstract Active: IDocument option
    abstract Open: copy: string -> IDocument * string
    abstract Create: title: string * systemLabel: int * description: string * loadValues: int -> IDocument
    abstract Import: file: string -> IDocument
    abstract Export: unit -> unit
    abstract StartZip: file: string * output: string -> unit
    abstract Analyze: file: string * timeout: TimeSpan -> AnalysisRun
