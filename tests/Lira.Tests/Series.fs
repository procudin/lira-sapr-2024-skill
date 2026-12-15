module Lira.Tests.Series

open System.IO
open Xunit
open Lira.Cli
open Lira.IO
open Lira.IO.Files

[<Fact>]
let ``Пробный запуск четырёх вариантов сохраняет порядок, схемы, группы и сочетания без ЛИРЫ`` () =
    use dir = new Folder()

    let inputs =
        [ "study-hinged"; "study-hinged6"; "study-frame3d"; "study-plate" ]
        |> List.map (fun n -> examplePath (n + ".json"))

    let args =
        [ "study"; "-Spec" ]
        @ inputs
        @ [ "-Name"; "Offline"; "-OutDir"; "серия рам"; "--dry-run" ]

    let code, reply = cli dir args
    equal (0, "dryRun", 4, 4) (code, J.str "reason" reply, J.int "count" reply, J.int "requested" reply)
    equal (Obj [ "mode", Str "Offline"; "started", Bool false ]) reply["session"]
    equal [||] (Directory.GetFiles(dir.Path, "*.lir", SearchOption.AllDirectories))

    let stats item =
        [ "systemLabel"; "nodeCount"; "elementCount"; "supportCount"; "cases"; "rsu"; "rsn" ]
        |> List.map (fun key -> J.int key (J.get "audit" item))

    equal
        [
            [ 2; 5; 4; 2; 7; 7; 5 ]
            [ 2; 5; 4; 2; 7; 7; 5 ]
            [ 5; 32; 40; 6; 7; 7; 8 ]
            [ 3; 99; 80; 36; 4; 4; 3 ]
        ]
        (J.array "items" reply |> Array.map stats |> Array.toList)

    for idx, span in [ "01", 4.; "02", 6. ] do
        let folder = dir.File("серия рам/Offline_" + idx)
        let model = J.read (folder </> "model.json")

        equal
            span
            (J.array "nodes" model
             |> Array.map (fun p -> (J.asArray p)[1] |> J.asNum)
             |> Array.max)

        equal
            [ "audit"; "groups"; "loads"; "model"; "study" ]
            (Directory.GetFiles folder |> Array.map stem |> Array.sort |> Array.toList)

[<Fact>]
let ``Ошибка во втором варианте не запускает первую модель и не оставляет неполную серию`` () =
    use dir = new Folder()
    let input = examplePath "study-hinged.json"
    let bad = dir.File "error.json"
    J.save bad (example "study-hinged.json" |> J.remove [ "loads" ])

    let code, reply =
        cli dir [ "study"; "-Spec"; input; bad; "-OutDir"; "results"; "-Name"; "Sample"; "-DryRun" ]

    equal 1 code
    Assert.Contains("Sample_02", J.str "error" reply)
    Assert.Contains("loads", J.str "error" reply)
    Assert.False(Directory.Exists(dir.File "results"))

[<Theory>]
[<InlineData("ok", 2, "B")>]
[<InlineData("review", 2, "B")>]
[<InlineData("timeout", 1, "A")>]
[<InlineData("stopped", 1, "A")>]
[<InlineData("incomplete", 1, "A")>]
[<InlineData("failed", 1, "A")>]
let ``Серия привязывает итог к последнему рассчитанному варианту и останавливается после сбоя`` status count last =
    use dir = new Folder()

    let jobs =
        [|
            for name in [ "A"; "B" ] ->
                { Name = name; Folder = newFolder (dir.File name); Hashes = Map.empty; Audit = Obj [] }
        |]

    let finish first (job: Job) =
        let session =
            Obj
                [
                    "mode", Str "Live"
                    "active", Str "working.lir"
                    "source", Str(job.Name + ".lir")
                    "tablesCreated", Int 0
                    if not first || status = "ok" || status = "review" then
                        "result", Str(job.Name + "-result.lir")
                ]

        Obj [ "status", Str(if first then status else "ok"); "session", session ]

    let reply = Batch.execute dir.Path jobs finish
    Batch.saveSession reply
    let session = J.read (dir.File "session.json")
    equal (status, count, 2) (J.str "status" reply, J.int "count" reply, J.int "requested" reply)

    equal
        (last + ".lir", "working.lir", count)
        (J.str "source" session, J.str "active" session, J.int "requests" session)

    equal (if count = 2 then Some(Str "B-result.lir") else None) (J.tryGet "result" session)
    equal 0 ((J.array "items" reply)[0] |> J.get "session" |> J.int "tablesCreated")
    equal (count = 2) (File.Exists(jobs[1].Path "run"))
    equal reply (J.read (dir.File "series.json"))

[<Theory>]
[<InlineData("grid", "grid-2.json", "grid-5.json", 19)>]
[<InlineData("slab", "slab.json", "slab.json", 80)>]
let ``Повторный запуск в занятую папку сохраняет модель, разметку и аудит побайтно`` command source other elements =
    use dir = new Folder()
    let output = dir.File "out"
    let build name = cli dir [ command; "-Spec"; examplePath name; "-OutDir"; output ]
    let code, first = build source
    equal (0, "ok") (code, J.str "status" first)

    let hashes () =
        [ "audit"; "model"; "groups" ]
        |> List.map (fun key -> hash (output </> (key + ".json")))

    let before = hashes ()
    let status, error = build other
    equal 1 status
    Assert.Contains("Каталог уже существует", J.str "error" error)
    equal before (hashes ())
    let checkedCode, report = cli dir [ "audit"; "-Spec"; output </> "model.json" ]
    equal (0, elements) (checkedCode, J.int "elementCount" report)

[<Fact>]
let ``Аудит различает повтор ключа nodes и отсутствие назначения сечения у КЭ 4`` () =
    use dir = new Folder()
    let path = dir.File "model.json"
    File.WriteAllText(path, """{"nodes":[],"nodes":[]}""")
    let run () = cli dir [ "audit"; "-Spec"; path ]
    let code, bad = run ()
    equal 1 code
    Assert.Contains("Дубликат ключа nodes", J.str "error" bad)
    let model = example "frame.json"
    let lost = J.set "assignments" (Arr((J.array "assignments" model)[..2])) model
    File.WriteAllText(path, J.encode lost)
    let auditCode, report = run ()
    equal 1 auditCode
    equal [| "missing_assignment" |] (J.array "errors" report |> Array.map (J.str "code"))
