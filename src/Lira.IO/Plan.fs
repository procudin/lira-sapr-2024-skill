namespace Lira.IO

open System
open System.Text.RegularExpressions
open Lira

module Plans =
    let label item =
        let s = J.asString item
        require (Regex.IsMatch(s, @"\A[а-яА-ЯёЁa-zA-Z0-9 _.,+\-×]{1,40}\z") && s.Trim() = s) $"Недопустимое имя «{s}»."
        s

    let private factors name count value =
        let a = J.asArray value
        require (a.Length = count) $"{name} требует {count} значений."
        Array.map (J.num name) a

    let private rsu index (o: Json) =
        J.fields [ "case"; "kind"; "gamma"; "long"; "factors" ] [ "sign"; "group" ] o
        require (J.id "case" o["case"] = index + 1) $"Проверьте порядок РСУ {index + 1}."

        let row =
            {
                Kind = Duration.parse (J.str "kind" o)
                Sign = (J.fallback "sign" (Int 0) o |> J.intIn "sign" 0 1) = 1
                Group = J.fallback "group" (Int 0) o |> J.intIn "group" 0 9
                Gamma = J.numIn "gamma" 0.01 99. o["gamma"]
                LongTerm = J.numIn "long" 0. 1. o["long"]
                Factors = factors "Коэффициенты РСУ" 5 o["factors"]
            }

        require
            (row.Row[7..]
             |> Array.forall (fun n -> n >= 0. && n <= 99. && abs (n - Math.Round(n, 2)) < 1e-10))
            "РСУ требуют неотрицательных чисел с точностью до 0.01."

        row

    type private ForceUnit =
        | Kilonewton
        | TonneForce

    let private magnitude source (dimension: float<'u>) raw : float<tf 'u> =
        match source with
        | Kilonewton -> raw * dimension * 1.<kN> / Units.gravity
        | TonneForce -> raw * dimension * 1.<tf>

    let private parseLoad units item =
        let kind = J.str "kind" item

        let extras =
            match kind with
            | "node"
            | "uniform"
            | "pressure" -> []
            | "point" -> [ "at" ]
            | "trapezoid" -> [ "at"; "end"; "endValue" ]
            | "platePoint" -> [ "x"; "y" ]
            | _ -> reject $"Не поддерживается вид нагрузки {kind}."

        J.fields ([ "kind"; "targets"; "axis"; "value" ] @ extras) [ "system" ] item
        let dir = Direction.parse (J.str "axis" item)

        let system =
            match J.fallback "system" (Str "global") item with
            | Str "global" -> Frame.Global
            | Str "local" when kind <> "node" -> Frame.Local
            | _ -> reject "Проверьте систему координат."

        let targets = J.array "targets" item |> Array.map (J.id "Номер цели")
        require (targets.Length > 0 && Array.distinct targets = targets) "targets требует уникальных номеров."

        let value dimension =
            let v = magnitude units dimension (J.num "value" item["value"])
            require (v <> 0.0<_> || kind = "trapezoid") "Нулевая нагрузка."
            v

        let length field = J.numIn field 0. 1e10 item[field] * 1.0<m>

        let point () =
            match dir with
            | Direction.Force a -> Concentrated.Force(a, value 1.)
            | Direction.Moment a -> Concentrated.Moment(a, value 1.<m>)
        // Параметры воздействия общие для всех целей. Меняется только номер узла или КЭ.
        let bindTarget =
            match kind with
            | "node" ->
                let p = point ()
                fun n -> Load.Node(NodeId n, p)
            | "point" ->
                let p, x = point (), length "at"
                fun n -> Load.Point(ElementId n, system, p, x)
            | "uniform" ->
                let q =
                    match dir with
                    | Direction.Force a -> Distributed.Force(a, value 1.<1 / m>)
                    | Direction.Moment a -> Distributed.Moment(a, value 1.<m / m>)

                fun n -> Load.Uniform(ElementId n, system, q)
            | "trapezoid" ->
                let a, b = length "at", length "end"
                let left = value 1.<1 / m>
                let right = magnitude units 1.<1 / m> (J.num "endValue" item["endValue"])
                require (left <> 0.<tf / m> || right <> 0.<tf / m>) "Нулевая нагрузка."
                require (b > a) "Вторая привязка трапеции должна быть больше первой."

                match dir with
                | Direction.Force axis when system = Frame.Global || axis <> Axis.X ->
                    fun n -> Load.Trapezoid(ElementId n, system, axis, a, b, left, right)
                | _ -> reject "Недоступное направление трапеции."
            | "pressure"
            | "platePoint" ->
                require
                    (dir = Direction.Force Axis.Z && system = Frame.Global)
                    "Для плиты используйте глобальную ось Z."

                if kind = "pressure" then
                    let q = value 1.<1 / m^2>
                    fun n -> Load.Pressure(ElementId n, q)
                else
                    let p, x, y = value 1., length "x", length "y"
                    fun n -> Load.PlatePoint(ElementId n, p, x, y)
            | _ -> reject $"Не поддерживается вид нагрузки {kind}."

        Array.map bindTarget targets

    let combination (c: Combination) = Obj [ "name", Str c.Name; "factors", J.nums c.Factors ]
    let combinations items = J.list combination items
    let readCombination item = { Name = J.str "name" item; Factors = J.array "factors" item |> Array.map J.asNum }

    let validate (plan: Json) =
        J.fields [ "mode"; "units"; "cases" ] [ "rsu"; "rsn" ] plan

        let mode =
            match J.str "mode" plan with
            | "replace" -> ReplaceAll
            | "extend" -> Extend
            | _ -> reject "Укажите mode extend или replace."

        let units =
            match J.str "units" plan with
            | "kN" -> Kilonewton
            | "tf" -> TonneForce
            | _ -> reject "Укажите kN или tf."

        let cases =
            J.array "cases" plan
            |> Array.mapi (fun i item ->
                J.fields [ "id"; "name"; "loads" ] [] item
                require (J.id "id" item["id"] = i + 1) "Нумеруйте загружения от 1 подряд."
                let loads = J.array "loads" item |> Array.collect (parseLoad units)
                require (mode = Extend || loads.Length > 0) $"Пустое загружение {i + 1} при замене."
                { Id = CaseId(i + 1); Name = label item["name"]; Loads = loads })

        require (cases.Length > 0) "Нет загружений."

        let unique (names: string array) =
            (names |> Array.distinctBy (fun n -> n.ToUpperInvariant())).Length = names.Length

        require (unique (cases |> Array.map (fun c -> c.Name))) "Повтор имени загружения."
        let rows = J.fallback "rsu" J.empty plan |> J.asArray
        require (not (J.has "rsu" plan) || rows.Length = cases.Length) "РСУ задаются для всех загружений."
        let settings = rows |> Array.mapi rsu
        let cols = J.fallback "rsn" J.empty plan |> J.asArray
        require (not (J.has "rsn" plan) || cols.Length > 0) "rsn должен быть непустым массивом."

        let rsn =
            cols
            |> Array.map (fun col ->
                J.fields [ "name"; "factors" ] [] col
                let name = label col["name"]
                let values = factors name cases.Length col["factors"]
                require (Array.exists ((<>) 0.) values) "Сочетание из нулей."

                let groups =
                    [|
                        for i = 0 to settings.Length - 1 do
                            let g = settings[i].Group

                            if g <> 0 && values[i] <> 0. then
                                yield g
                    |]

                require (Array.distinct groups = groups) $"РСН {name} содержит взаимоисключающие загружения."
                { Name = name; Factors = values })

        require (unique (rsn |> Array.map (fun c -> c.Name))) "Повтор имени РСН."
        { Mode = mode; Cases = cases; Rsu = settings; Rsn = rsn }

    let checkGeometry topology (plan: Plan) =
        for c in plan.Cases do
            Array.iter (Load.checkGeometry topology) c.Loads

    let counts plan =
        [
            "cases", Int plan.Cases.Length
            "newLoads", Int(plan.Cases |> Array.sumBy (fun c -> c.Loads.Length))
            "rsu", Int plan.Rsu.Length
            "rsn", Int plan.Rsn.Length
        ]
