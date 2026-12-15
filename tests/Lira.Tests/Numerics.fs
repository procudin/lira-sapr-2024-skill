module Lira.Tests.Numerics

open System
open System.Runtime.Intrinsics
open Xunit
open Lira
open Lira.Benchmarks

// Сравниваем биты, в том числе знак нуля. Здесь проверяется сохранение алгоритма
// суммирования, а не физическая погрешность экспериментальных данных.
let private bits (v: Vec3<'u>) =
    let b x = BitConverter.DoubleToInt64Bits(float x)
    struct (b v.X, b v.Y, b v.Z)

let private r = sqrt 0.5

let private tilted =
    { Ex = Vector.make 0.5 r -0.5; Ey = Vector.make r 0. r; Ez = Vector.make 0.5 -r -0.5 }

[<Fact>]
let ``При взаимном погашении больших сил сохраняется малая проекция на две оси`` () =
    // Строки X и Z дают ±2^53 + sqrt(0.5) ∓ 2^53. Обычное сложение теряет малое слагаемое.
    let a = 18014398509481984.<kN>
    let actual = Statics.rotate tilted (Vector.make a 1.<kN> -a)
    equal (bits (Vector.make (r * 1.<kN>) (2. * r * a) (r * 1.<kN>))) (bits actual)

[<Fact>]
let ``Поворот не теряет малые моменты и воспроизводит суммирование по компонентам`` () =
    let random = Random 541
    let sample () = Math.ScaleB(random.NextDouble() * 2. - 1., random.Next(-1074, 990)) * 1.<kN m>
    let point () = Vector.make (float (random.Next(1, 100)) * 1.<m>) (random.NextDouble() * 8.<m>) -3.<m>
    let origin = Vector.make 0.<m> 0.<m> 0.<m>
    let axes = Array.init 37 (fun i -> Statics.axes origin (point ()) (float i * 17.<deg>) |> snd)

    for i = 0 to 9999 do
        let basis = axes[i % axes.Length]
        let a = sample ()
        let v = Vector.make a (sample ()) (if i % 3 = 0 then -a else sample ())
        let componentOf f = Accurate.sum [ f basis.Ex * v.X; f basis.Ey * v.Y; f basis.Ez * v.Z ]
        let expected = Vector.make (componentOf _.X) (componentOf _.Y) (componentOf _.Z)
        Assert.Equal(bits expected, bits (Rotation.scalar basis v))

        if Vector256.IsHardwareAccelerated then
            Assert.Equal(bits expected, bits (Rotation.simd basis v))

        Assert.Equal(bits expected, bits (Statics.rotate basis v))

[<Fact>]
let ``Поворот сохраняет субнормальные числа и нормализует знак нуля как исходная сумма`` () =
    let tiny = Double.Epsilon * 1.<kN>
    let v = Vector.make tiny -tiny -0.<kN>
    equal (bits (Vector.make tiny -tiny 0.<kN>)) (bits (Statics.rotate Statics.globalAxes v))

[<Fact>]
let ``Переполнение отдельной проекции не пропускает бесконечность в баланс`` () =
    let f = Double.MaxValue * 1.<kN>
    refused "Переполнение суммы" (fun () -> Statics.rotate tilted (Vector.make f f f))

[<Fact>]
let ``Неконечные слагаемые не проходят ни поворот, ни суммирование сил`` () =
    for bad in [ Double.NaN; Double.NegativeInfinity; Double.PositiveInfinity ] do
        let force = Vector.make 0.<kN> (bad * 1.<kN>) 0.<kN>
        refused "Переполнение суммы" (fun () -> Statics.rotate Statics.globalAxes force)

        for n in 1..4 do
            let terms = Array.create n Statics.zero
            terms[n - 1] <- { Statics.zero with Force = force }
            refused "Переполнение суммы" (fun () -> Statics.sum terms)

[<Fact>]
let ``Сумма сил и моментов сохраняет разные остатки после компенсации и нулевой вклад`` () =
    let entry x =
        {
            Force = Vector.make (x * 1.<kN>) (-x * 1.<kN>) 0.<kN>
            Moment = Vector.make 0.<kN m> (x * 2.<kN m>) (-x * 4.<kN m>)
        }

    for items, expected in
        [
            [||], 0.
            [| 2. |], 2.
            [| 3.; -2. |], 1.
            [| 1e20; 3.; -1e20 |], 3.
            [| 1e20; 3.; 1e16; 4.; -1e20; -1e16 |], 7.
        ] do
        let found = items |> Array.map entry |> Statics.sum
        equal (entry expected) found

[<Fact>]
let ``После длинного ряда точных сумм первый остаток сохраняется до погашения больших сил`` () =
    let terms = Array.create 100000 1.<kN>
    equal 100000.<kN> (Accurate.sumBy id terms)
    // У 2^80 шаг double больше 100000 кН. Остаток понадобится и при следующем сложении.
    let large = Math.ScaleB(1., 80) * 1.<kN>
    let withLarge = Array.append terms [| large; -0.5<kN>; -large |]
    equal 99999.5<kN> (Accurate.sumBy id withLarge)

[<Fact>]
let ``Короткие и длинные суммы совпадают побитно с полным разложением на частичные суммы`` () =
    let random = Random 215

    for i = 0 to 999 do
        let terms =
            Array.init (i % 37) (fun _ -> Math.ScaleB(random.NextDouble() * 2. - 1., random.Next(-1074, 990)))

        let reference = Accurate.sum terms |> BitConverter.DoubleToInt64Bits
        let actual = Accurate.sumBy id terms |> BitConverter.DoubleToInt64Bits
        Assert.Equal(reference, actual)

[<Fact>]
let ``Для допуска равновесия складываются модули каждого вклада до взаимного погашения`` () =
    let a = { Force = Vector.make -3.<kN> 1.<kN> 2.<kN>; Moment = Vector.make 7.<kN m> -5.<kN m> -4.<kN m> }
    let total = Statics.sumAbs [| a; Statics.scale -1. a |]
    equal (Vector.make 6.<kN> 2.<kN> 4.<kN>) total.Force
    equal (Vector.make 14.<kN m> 10.<kN m> 8.<kN m>) total.Moment

[<Fact>]
let ``Сочетание учитывает знак и коэффициент каждой строки независимо по столбцам`` () =
    let terms = [| struct (1., [| 2.; 1e20 |]); struct (2., [| 3.; 3. |]); struct (-1., [| -4.; 1e20 |]) |]
    let first = Superposition.compareComponent (CsvTable 58) false terms 0 11.
    let second = Superposition.compareComponent (CsvTable 58) false terms 1 6.
    equal (12., 1.) (first.Expected, first.Delta)
    Assert.True(first.Delta > first.Limit)
    equal (6., 0.) (second.Expected, second.Delta)

[<Fact>]
let ``Расширенный допуск для нуля действует только на перемещения в миллиметрах`` () =
    let compare mm = Superposition.compareComponent (CsvTable 23) mm [| struct (2., [| 0. |]) |] 0 0.00015
    let plain, expanded = compare false, compare true
    Assert.False(plain.ZeroLimited)
    Assert.True(plain.Delta > plain.Limit)
    Assert.True(expanded.ZeroLimited)
    // Удваиваем погрешность исходной строки и добавляем шаг итоговой CSV и запас.
    // 1e-18 мм покрывает округление последних разрядов double для этих допусков.
    Assert.InRange(abs (plain.Limit - (2e-5 + 1e-6 + 1e-12)), 0., 1e-18)
    Assert.InRange(abs (expanded.Limit - (2e-4 + 1e-6 + 1e-12)), 0., 1e-18)

[<Fact>]
let ``Нагрузка на отсутствующий стержень не исчезает при построении индекса`` () =
    let model, cuts, loads = Frames.create 2 1
    let bad = { loads[0] with Target = OnMember(ElementId 999) }
    refused "Нагрузка на отсутствующий КЭ 999" (fun () -> Balance.analyze model cuts [| bad |] Balance.caseRelative)

[<Fact>]
let ``Проверка каркаса для замеров отличает пропавшую нагрузку от равновесия`` () =
    let model, cuts, loads = Frames.create 3 2
    // Два этажа, по 9 колонн и 12 ригелей. Сверху 9 сил по 10 кН.
    equal (27, 42, 9) (model.Points.Count, model.Members.Count, loads.Length)
    let result = Balance.analyze model cuts loads Balance.caseRelative
    equal -90.<kN> result.External.Force.Z
    equal 90.<kN> result.SupportSum.Force.Z
    Frames.verify 3 result
    let missing = Balance.analyze model cuts loads[1..] Balance.caseRelative
    refused "Нарушено равновесие" (fun () -> Frames.verify 3 missing)
