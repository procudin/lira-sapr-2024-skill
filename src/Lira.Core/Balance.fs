namespace Lira

type Equilibrium = { Residual: Wrench; Tolerance: Wrench }

type ReleaseCheck =
    {
        Hinge: Release
        Section: CutId
        Value: float<kN m>
        Tolerance: float<kN m>
    }

    member x.Passed = abs x.Value <= x.Tolerance

type BalanceIssue =
    | Imbalance of location: string * components: string array * Equilibrium
    | HingeMoment of ReleaseCheck

type BalanceResult =
    {
        Reactions: (NodeId * Wrench) array
        Hinges: ReleaseCheck array
        External: Wrench
        SupportSum: Wrench
        Total: Equilibrium
        FreeMaximum: Wrench
        MemberMaximum: Wrench
        Issues: BalanceIssue array
    }

module Balance =
    let absolute =
        {
            Force = Vector.make 0.000035<kN> 0.000035<kN> 0.000035<kN>
            Moment = Vector.make 0.00012<kN m> 0.00012<kN m> 0.00012<kN m>
        }

    let caseRelative = 2.5e-6
    let comboRelative = 1.2e-5
    let private free = { Translation = (false, false, false); Rotation = (false, false, false) }

    let analyze (geometry: FrameGeometry) (members: Map<ElementId, LocalCut array>) (inputs: Applied array) relative =
        let issues = ResizeArray<BalanceIssue>()

        let balance where scale (terms: Wrench seq) =
            let values = Array.ofSeq terms
            let residual = Statics.sum values
            let uncertainty = values |> Array.map Statics.absValues |> Statics.sum |> Statics.scale relative
            let tolerance = Statics.sum [ Statics.scale scale absolute; uncertainty ]
            let result = { Residual = residual; Tolerance = tolerance }

            let bad =
                Array.map3
                    (fun key value limit -> if abs value > limit then Some key else None)
                    Statics.components
                    (Statics.values residual)
                    (Statics.values tolerance)
                |> Array.choose id

            if bad.Length > 0 then
                issues.Add(Imbalance(where, bad, result))

            result

        let nodal = geometry.Points |> Map.map (fun _ _ -> ResizeArray<Wrench>())
        let onBars = geometry.Members |> Map.map (fun _ _ -> ResizeArray<Wrench>())

        let external =
            inputs
            |> Array.map (fun load ->
                match load.Target with
                | AtNode node -> nodal[node].Add(Statics.scale -1. load.Action)
                | OnMember e -> onBars[e].Add load.Action

                Statics.transfer load.Origin load.Action)

        let mutable barMax = Statics.zero

        for KeyValue(ElementId n as e, bar) in geometry.Members do
            let cuts = members[e]
            let start = Statics.endAction bar.Basis false cuts[0]
            let finish = Statics.endAction bar.Basis true (Array.last cuts)
            nodal[bar.Start].Add start
            nodal[bar.Finish].Add finish
            let arm = Vector.sub geometry.Points[bar.Finish] geometry.Points[bar.Start]

            let actions =
                seq {
                    yield start
                    yield Statics.transfer arm finish
                    yield! onBars[e]
                }

            let result = balance $"КЭ {n}" 1. actions
            barMax <- Statics.maxAbs barMax result.Residual

        let hinges =
            geometry.Releases
            |> Array.map (fun hinge ->
                let cuts = members[hinge.Member]
                let index = if hinge.AtEnd then cuts.Length else 1
                let mv = cuts[index - 1].Moment

                let value =
                    match hinge.Rotation with
                    | Axis.X -> mv.X
                    | Axis.Y -> mv.Y
                    | Axis.Z -> mv.Z

                let check = { Hinge = hinge; Section = CutId index; Value = value; Tolerance = 1e-5<kN m> }

                if not check.Passed then
                    issues.Add(HingeMoment check)

                check)

        let reactions = ResizeArray<NodeId * Wrench>()
        let mutable nodeMax = Statics.zero

        for KeyValue(NodeId n as key, terms) in nodal do
            let support = geometry.Supports.TryFind key |> Option.defaultValue free

            if support <> free then
                reactions.Add(key, Statics.sum terms |> Statics.select true support)

            let result =
                terms
                |> Seq.map (Statics.select false support)
                |> balance $"Свободные компоненты узла {n}" 1.

            nodeMax <- Statics.maxAbs nodeMax result.Residual

        let supports =
            reactions
            |> Seq.map (fun (n, w) -> Statics.transfer geometry.Points[n] w)
            |> Array.ofSeq

        let result = balance "Рама" (max 1. (float supports.Length)) (Array.append external supports)

        {
            Reactions = reactions.ToArray()
            Hinges = hinges
            External = Statics.sum external
            SupportSum = Statics.sum supports
            Total = result
            FreeMaximum = nodeMax
            MemberMaximum = barMax
            Issues = issues.ToArray()
        }
