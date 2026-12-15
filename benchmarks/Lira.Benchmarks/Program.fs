module Lira.Benchmarks.Program

open System
open System.Diagnostics
open System.Globalization
open System.IO
open System.Runtime.Intrinsics
open Lira
open Lira.IO

// Один поток. Подготовка модели и контроль ответа находятся за границами замера.
let private measure label repeats run check =
    let once () =
        let before = GC.GetAllocatedBytesForCurrentThread()
        let start = Stopwatch.GetTimestamp()
        let result = run ()
        let elapsed = Stopwatch.GetElapsedTime(start).TotalMilliseconds
        let allocated = GC.GetAllocatedBytesForCurrentThread() - before
        check result
        elapsed, allocated

    for _ in 1..3 do
        once () |> ignore

    let samples = Array.init repeats (fun _ -> once ())
    let median f = (Array.map f samples |> Array.sort)[repeats / 2]
    printfn "%-26s %11.3f %15d" label (median fst) (median snd)

let private rotations () =
    let random = Random 42
    let coord () = (random.NextDouble() - 0.5) * 10.<m>
    let zero = Vector.make 0.<m> 0.<m> 0.<m>

    let axes =
        Array.init 1024 (fun _ ->
            Statics.axes zero (Vector.make (coord ()) (coord ()) (coord ())) (random.NextDouble() * 180.<deg>)
            |> snd)

    let force () = (random.NextDouble() - 0.5) * 200.<kN>
    let values = Array.init 100000 (fun _ -> Vector.make (force ()) (force ()) (force ()))
    let target = Array.zeroCreate values.Length

    let run () =
        for i = 0 to values.Length - 1 do
            target[i] <- Statics.rotate axes[i % axes.Length] values[i]

        target

    let verify (found: Vec3<kN> array) =
        for i = 0 to found.Length - 1 do
            // Смена ортонормированного базиса сохраняет длину. Допускаем погрешность 1e-12 от нормы.
            let original = Vector.norm values[i]
            require (abs (Vector.norm found[i] - original) <= original * 1e-12) "Изменилась длина вектора."

    measure "rotate 100000" 15 run verify

let private balance (width, floors) =
    let frame, cuts, inputs = Frames.create width floors

    measure
        $"balance {frame.Members.Count}"
        9
        (fun () -> Balance.analyze frame cuts inputs Balance.caseRelative)
        (Frames.verify width)

let private fromFiles folder =
    let plan = J.read (Path.Combine(folder, "plan.json")) |> Plans.validate
    let verify result = require (J.str "status" result = "ok") "Проверка выгрузки не прошла."
    measure "reactions" 15 (fun () -> Reactions.run folder) verify
    measure "check" 15 (fun () -> Check.run plan folder) verify

[<EntryPoint>]
let main args =
    CultureInfo.CurrentCulture <- CultureInfo.InvariantCulture
    Text.Encoding.RegisterProvider(Text.CodePagesEncodingProvider.Instance)

    try
        let results =
            match args with
            | [||] -> None
            | [| "--results"; folder |] -> Some folder
            | _ -> reject "Допустимый аргумент — --results <каталог выгрузки стержневой модели>."

        printfn ".NET %O, Vector256 = %b" Environment.Version Vector256.IsHardwareAccelerated
        printfn "%-26s %11s %15s" "Сценарий" "мс" "байт"
        rotations ()
        List.iter balance [ 8, 2; 24, 8; 45, 10 ]
        Option.iter fromFiles results
        0
    with ex ->
        eprintfn "%s" (errorText ex)
        1
