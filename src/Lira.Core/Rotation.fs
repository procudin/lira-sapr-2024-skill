namespace Lira

open System
open System.Runtime.Intrinsics

type Basis = { Ex: Vec3<1>; Ey: Vec3<1>; Ez: Vec3<1> }

module internal Rotation =
    let scalar basis (v: Vec3<'u>) =
        let a = Vector.scale v.X basis.Ex
        let b = Vector.scale v.Y basis.Ey
        let c = Vector.scale v.Z basis.Ez
        Vector.make (Accurate.three a.X b.X c.X) (Accurate.three a.Y b.Y c.Y) (Accurate.three a.Z b.Z c.Z)

    // Каналы X, Y, Z независимы. Четвёртый всегда нулевой.
    // Сохраняем порядок операций Accurate.three, включая остатки при смене знаков.
    let inline private split (x: Vector256<double>) (y: Vector256<double>) =
        let swap = Vector256.LessThan(Vector256.Abs x, Vector256.Abs y)
        let a = Vector256.ConditionalSelect(swap, y, x)
        let b = Vector256.ConditionalSelect(swap, x, y)
        let hi = a + b
        struct (hi, b - (hi - a))

    let inline private project (axis: Vec3<1>) (value: float<'u>) =
        Vector256.Create(axis.X, axis.Y, axis.Z, 0.) * float value

    let simd basis (v: Vec3<'u>) : Vec3<'u> =
        let a = project basis.Ex v.X
        let b = project basis.Ey v.Y
        let c = project basis.Ez v.Z
        let struct (ab, lo) = split b a
        let struct (c', lo1) = split c lo
        let struct (hi, lo2) = split c' ab
        let result = ((Vector256<double>.Zero + lo1) + lo2) + hi

        require
            (Vector256.LessThanAll(Vector256.Abs result, Vector256.Create(Double.PositiveInfinity)))
            "Переполнение суммы."

        {
            X = LanguagePrimitives.FloatWithMeasure<'u>(result.GetElement 0)
            Y = LanguagePrimitives.FloatWithMeasure<'u>(result.GetElement 1)
            Z = LanguagePrimitives.FloatWithMeasure<'u>(result.GetElement 2)
        }

    let apply basis (v: Vec3<'u>) =
        if Vector256.IsHardwareAccelerated then
            simd basis v
        else
            scalar basis v
