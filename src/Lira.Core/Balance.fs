namespace Lira

open System.Collections.Generic

[<Struct>]
type Equilibrium = { Residual: Wrench; Tolerance: Wrench }

type ReleaseCheck =
    {
        Hinge: Release
        Section: CutId
        Value: float<kN m>
        Tolerance: float<kN m>
    }

    member x.Passed = abs x.Value <= x.Tolerance

[<Struct; RequireQualifiedAccess>]
type BalanceLocation =
    | Element of element: ElementId
    | Node of node: NodeId
    | Frame

type BalanceIssue =
    | Imbalance of location: BalanceLocation * components: string array * Equilibrium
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
    type private NodeActions = { Point: Position; Terms: ResizeArray<Wrench> }

    let absolute =
        {
            Force = Vector.make 0.000035<kN> 0.000035<kN> 0.000035<kN>
            Moment = Vector.make 0.00012<kN m> 0.00012<kN m> 0.00012<kN m>
        }

    let caseRelative = 2.5e-6
    let comboRelative = 1.2e-5
    let private free = { Translation = (false, false, false); Rotation = (false, false, false) }

    let internal exceeds (residual: Wrench) (tolerance: Wrench) =
        let outside (v: Vec3<'u>) (limit: Vec3<'u>) = abs v.X > limit.X || abs v.Y > limit.Y || abs v.Z > limit.Z

        outside residual.Force tolerance.Force
        || outside residual.Moment tolerance.Moment

    let internal analyzeWith
        observe
        (geometry: FrameGeometry)
        (members: Map<ElementId, LocalCut array>)
        (inputs: Applied array)
        relative
        =
        let issues = ResizeArray<BalanceIssue>()

        let balance where scale values =
            let residual = Statics.sumArray values
            let uncertainty = Statics.sumAbs values |> Statics.scale relative
            let tolerance = Statics.sumArray [| Statics.scale scale absolute; uncertainty |]
            let result = { Residual = residual; Tolerance = tolerance }

            observe where result

            if exceeds residual tolerance then
                let bad =
                    Array.map3
                        (fun key value limit -> if abs value > limit then Some key else None)
                        Statics.components
                        (Statics.values residual)
                        (Statics.values tolerance)
                    |> Array.choose id

                issues.Add(Imbalance(where, bad, result))

            result

        // Повторный поиск ключей-структур в Map упаковывает их при каждом сравнении.
        // Локальные индексы служат только для поиска. Порядок обхода по-прежнему задают Map.
        let nodal = Dictionary<NodeId, NodeActions>(geometry.Points.Count)

        geometry.Points
        |> Map.iter (fun key p -> nodal.Add(key, { Point = p; Terms = ResizeArray() }))

        let constraints = Dictionary<NodeId, Support>(geometry.Supports)
        let sections = Dictionary<ElementId, LocalCut array>(members)
        let onBars = Dictionary<ElementId, ResizeArray<Wrench>>()

        let external =
            inputs
            |> Array.map (fun load ->
                match load.Target with
                | AtNode node -> nodal[node].Terms.Add(Statics.scale -1. load.Action)
                | OnMember e ->
                    match onBars.TryGetValue e with
                    | true, actions -> actions.Add load.Action
                    | _ ->
                        if not (geometry.Members.ContainsKey e) then
                            let (ElementId id) = e
                            reject $"Нагрузка на отсутствующий КЭ {id}."

                        let actions = ResizeArray<Wrench>()
                        actions.Add load.Action
                        onBars.Add(e, actions)

                Statics.transfer load.Origin load.Action)

        let mutable barMax = Statics.zero

        for KeyValue(e, bar) in geometry.Members do
            let cuts = sections[e]
            let start = Statics.endAction bar.Basis false cuts[0]
            let finish = Statics.endAction bar.Basis true (Array.last cuts)
            let first = nodal[bar.Start]
            let last = nodal[bar.Finish]
            first.Terms.Add start
            last.Terms.Add finish
            let arm = Vector.sub last.Point first.Point

            let transferred = Statics.transfer arm finish

            let actions =
                match onBars.TryGetValue e with
                | false, _ -> [| start; transferred |]
                | true, loads ->
                    let terms = Array.zeroCreate (loads.Count + 2)
                    terms[0] <- start
                    terms[1] <- transferred
                    loads.CopyTo(terms, 2)
                    terms

            let result = balance (BalanceLocation.Element e) 1. actions
            barMax <- Statics.maxAbs barMax result.Residual

        let hinges =
            geometry.Releases
            |> Array.map (fun hinge ->
                let cuts = sections[hinge.Member]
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

        for KeyValue(key, _) in geometry.Points do
            let support = constraints.GetValueOrDefault(key, free)
            let actions = nodal[key].Terms.ToArray()

            if support <> free then
                reactions.Add(key, Statics.sumArray actions |> Statics.select true support)

                for i = 0 to actions.Length - 1 do
                    actions[i] <- Statics.select false support actions[i]

            let result = balance (BalanceLocation.Node key) 1. actions

            nodeMax <- Statics.maxAbs nodeMax result.Residual

        let supports =
            reactions
            |> Seq.map (fun (n, w) -> Statics.transfer nodal[n].Point w)
            |> Array.ofSeq

        let result =
            balance BalanceLocation.Frame (max 1. (float supports.Length)) (Array.append external supports)

        {
            Reactions = reactions.ToArray()
            Hinges = hinges
            External = Statics.sumArray external
            SupportSum = Statics.sumArray supports
            Total = result
            FreeMaximum = nodeMax
            MemberMaximum = barMax
            Issues = issues.ToArray()
        }

    let analyze geometry members inputs relative = analyzeWith (fun _ _ -> ()) geometry members inputs relative
