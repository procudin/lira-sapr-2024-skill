namespace Lira

open System.Collections.Generic

/// ЛИРА округляет величины и привязки до шести значащих цифр. Код, направление,
/// номер объекта и загружения точны. Одинаковые строки учитываются с кратностью.
module LoadMatching =
    let private key (row: LoadRow) = row.Case, row.Target, row.Code, row.Direction

    let private fits (a: LoadRow) (b: LoadRow) =
        a.Values.Length = b.Values.Length
        && Array.forall2 (close 1e-10 6e-6) a.Values b.Values

    // При нескольких допустимых парах жадный выбор может лишить следующую строку
    // единственного варианта. Ищем увеличивающий путь без рекурсии и матрицы смежности.
    let private unmatched (rows: LoadRow array) (available: LoadRow array) =
        let owner = Array.create available.Length -1
        let assigned = Array.create rows.Length -1
        let seen = Array.create available.Length -1
        let previous = Array.zeroCreate available.Length
        let todo = Queue<int>()

        let cannotAssign start =
            todo.Clear()
            todo.Enqueue start
            let mutable free = -1

            while todo.Count > 0 && free < 0 do
                let i = todo.Dequeue()
                let mutable j = 0

                while j < available.Length && free < 0 do
                    if seen[j] <> start && fits rows[i] available[j] then
                        seen[j] <- start
                        previous[j] <- i
                        if owner[j] < 0 then free <- j else todo.Enqueue owner[j]

                    j <- j + 1

            let mutable dest = free

            while dest >= 0 do
                let i = previous[dest]
                owner[dest] <- i
                let former = assigned[i]
                assigned[i] <- dest
                dest <- former

            free < 0

        seq { 0 .. rows.Length - 1 }
        |> Seq.tryFind cannotAssign
        |> Option.map (fun i -> rows[i])

    /// Находит неподтверждённую нагрузку. В режиме extend могут остаться и другие строки.
    let tryMissing (expected: LoadRow array) (actual: LoadRow array) =
        let groups = Array.groupBy key actual |> readOnlyDict

        Array.groupBy key expected
        |> Array.tryPick (fun (k, rows) ->
            match groups.TryGetValue k with
            | false, _ -> Some rows[0]
            | true, pool when rows.Length = 1 ->
                if Array.exists (fits rows[0]) pool then
                    None
                else
                    Some rows[0]
            | true, pool when
                rows.Length = pool.Length
                && (Array.forall2 fits rows pool
                    || Array.forall2 fits (Array.sortBy _.Values rows) (Array.sortBy _.Values pool))
                ->
                None
            | true, pool -> unmatched rows pool)
