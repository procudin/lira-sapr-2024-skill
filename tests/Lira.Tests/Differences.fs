module Lira.Tests.Differences

open Xunit
open Lira
open Lira.IO

let private uniform direction value =
    Native.rowJson { Code = 16; Case = CaseId 2; Target = 1; Direction = direction; Values = [| value; 0.; 0.; 0. |] }

let private loads values = Obj [ "loads", Arr values; "units", Str "tf"; "length", Str "m"; "rsuRows", J.empty ]

let private baseline tables inputs = Obj [ "tables", tables; "inputs", inputs ]
let private nodes = J.parse """{"nodes":[[1,0,0,0],[2,4,0,3]]}"""

[<Fact>]
let ``Без исходного снимка нагрузок и сочетаний сравниваются только известные узлы`` () =
    let now = J.update [ "rsn", J.empty; "table22", J.parse "[[1,3]]" ] nodes
    let report = Diff.compare (baseline nodes Null) now (loads [| uniform 3 1. |])
    equal (J.strings [ "nodes" ]) report["compared"]
    equal (J.strings [ "table22"; "rsn"; "loads"; "rsuRows" ]) report["unknown"]
    equal (Obj []) report["delta"]

[<Theory>]
[<InlineData("length", "mm")>]
[<InlineData("units", "kN")>]
let ``Смена единиц блокирует численное сравнение нагрузок и РСУ`` field units =
    let before = baseline (Obj []) (loads [| uniform 3 1. |])
    let now = loads [| uniform 3 2. |] |> J.set field (Str units)
    let report = Diff.compare before (Obj []) now
    equal (J.strings [ "loads"; "rsuRows" ]) report["unknown"]
    equal (Obj []) report["delta"]

[<Fact>]
let ``Перестановка строк при тех же номерах не меняет координаты и воздействия`` () =
    let before = baseline nodes (loads [| uniform 3 1.; uniform 3 2. |])
    let reversed = Obj [ "nodes", Arr(J.array "nodes" nodes |> Array.rev) ]
    let report = Diff.compare before reversed (loads [| uniform 3 2.; uniform 3 1. |])
    equal (Obj []) report["counts"]
    equal (J.strings [ "nodes"; "loads"; "rsuRows" ]) report["compared"]

[<Fact>]
let ``Удаление узла 1, перенос узла 2 и добавление узла 3 распознаются по номерам`` () =
    let now = J.parse """{"nodes":[[3,0,0,0],[2,5,0,3]]}"""
    let report = Diff.compare (baseline nodes Null) now (loads [||])

    let delta =
        J.parse
            """{"added":[{"id":3,"before":null,"after":[3,0,0,0]}],
      "removed":[{"id":1,"before":[1,0,0,0],"after":null}],
      "changed":[{"id":2,"before":[2,4,0,3],"after":[2,5,0,3]}]}"""

    Assert.True(J.equal delta (J.get "nodes" report["delta"]))
    Assert.True(J.equal (J.parse """{"added":1,"removed":1,"changed":1}""") (J.get "nodes" report["counts"]))

[<Fact>]
let ``Для РСУ, РСН и расчётных сечений сохраняются прежнее и новое значения`` () =
    let tables = J.parse """{"rsn":[{"name":"G+Q","factors":[1,1]}],"table22":[[7,3]]}"""
    let after = J.parse """{"rsn":[{"name":"G+Q","factors":[1,0.85]}],"table22":[[7,9]]}"""
    let rsu rows = loads [||] |> J.set "rsuRows" (J.parse rows)
    let report = Diff.compare (baseline tables (rsu "[[1,1]]")) after (rsu "[[1,1.2]]")

    for field, key, a, b in
        [
            "rsuRows", 1, J.parse "[1,1]", J.parse "[1,1.2]"
            "rsn", 1, (J.array "rsn" tables)[0], (J.array "rsn" after)[0]
            "table22", 7, J.parse "[7,3]", J.parse "[7,9]"
        ] do
        let actual = J.get field report["delta"]
        equal J.empty actual["added"]
        equal J.empty actual["removed"]
        let change = J.array "changed" actual |> Array.exactlyOne
        equal (Int key, a, b) (change["id"], change["before"], change["after"])

[<Fact>]
let ``Две одинаковые нагрузки остаются двумя отдельными воздействиями`` () =
    let a, b = uniform 3 1., uniform 3 2.
    let report = Diff.compare (baseline (Obj []) (loads [| a; b |])) (Obj []) (loads [| a; b; a |])
    let change = J.get "loads" report["delta"] |> J.array "changed" |> Array.exactlyOne
    Assert.True(J.equal (J.remove [ "values" ] a) change["id"])
    equal (Arr [| a["values"]; b["values"] |]) change["before"]
    equal (Arr [| a["values"]; a["values"]; b["values"] |]) change["after"]

[<Fact>]
let ``При переносе с Z на X удаляется направление 3 и появляется 1`` () =
    let report =
        Diff.compare (baseline (Obj []) (loads [| uniform 3 1. |])) (Obj []) (loads [| uniform 1 1. |])

    let direction key =
        J.get "loads" report["delta"]
        |> J.array key
        |> Array.exactlyOne
        |> J.get "id"
        |> J.int "direction"

    equal (3, 1) (direction "removed", direction "added")
    equal J.empty (J.get "loads" report["delta"] |> J.get "changed")

[<Fact>]
let ``Повтор номера узла останавливает сопоставление`` () =
    let bad = J.parse """{"nodes":[[1,0,0,0],[1,4,0,0]]}"""
    refused "номера строк повторяются" (fun () -> Diff.compare (baseline nodes Null) bad (loads [||]))
