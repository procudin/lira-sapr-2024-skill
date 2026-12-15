module Lira.Benchmarks.Frames

open Lira

// Одинаковые колонны с шагом 4 × 5 м. На каждый узел покрытия действует 10 кН вниз.
// Все колонны укорачиваются одинаково, ригели не изгибаются. Усилия задаём аналитически.
let create width floors =
    let grid n (spacing: float<m>) = Array.init n (fun i -> float i * spacing)
    let part n = { Sections = Array.create floors (SectionId 1); Divisions = Array.create n 1 }
    let fixedAxes = Set.ofArray (Dof.active 5)

    let plan =
        {
            System = 5
            Xs = grid width 4.<m>
            Ys = grid width 5.<m>
            Levels = grid (floors + 1) 3.<m>
            Parts = Map [ Part.Column, part floors; Part.BeamX, part (width - 1); Part.BeamY, part (width - 1) ]
            Supports =
                Map
                    [
                        for i in 1..width do
                            for j in 1..width -> (i, j), fixedAxes
                    ]
        }

    let mesh, _ = Mesh.frame plan
    let points = mesh.Points |> Array.mapi (fun i p -> NodeId(i + 1), p) |> Map.ofArray

    let members =
        mesh.Elements
        |> Array.mapi (fun i bar -> ElementId(i + 1), Statics.memberOf points bar.Nodes[0] bar.Nodes[1] 0.<deg>)
        |> Map.ofArray

    let fixedEnd = { Translation = true, true, true; Rotation = true, true, true }

    let geometry =
        {
            Points = points
            Members = members
            Supports = mesh.Supports |> Map.map (fun _ _ -> fixedEnd)
            Releases = [||]
        }

    let cuts =
        members
        |> Map.map (fun _ bar ->
            let column = points[bar.Start].Z <> points[bar.Finish].Z

            let cut =
                {
                    Axial = if column then -10.<kN> else 0.<kN>
                    ShearY = 0.<kN>
                    ShearZ = 0.<kN>
                    Moment = Statics.zero.Moment
                }

            [| cut; cut |])

    let load = { Statics.zero with Force = Vector.make 0.<kN> 0.<kN> -10.<kN> }

    let inputs =
        [|
            for KeyValue(id, p) in points do
                if p.Z = plan.Levels[floors] then
                    yield { Target = AtNode id; Origin = p; Action = load }
        |]

    geometry, cuts, inputs

let verify width (result: BalanceResult) =
    // Все ненулевые силы здесь целые и точно представимы в double.
    let support = { Statics.zero with Force = Vector.make 0.<kN> 0.<kN> 10.<kN> }
    require (result.Issues.Length = 0 && result.Reactions.Length = width * width) "Нарушено равновесие каркаса."
    require (result.Reactions |> Array.forall (fun (_, w) -> w = support)) "Неверная реакция опоры."
