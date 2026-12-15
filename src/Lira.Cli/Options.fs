namespace Lira.Cli

open System
open System.IO
open Lira
open Lira.IO.Files

/// Поддерживаются прежние имена -OutFile, -NewView и форма --out-file, --new-view.
/// Для нескольких путей используйте отдельные аргументы после одного -Spec.
type Options =
    private
        {
            Command: string
            Values: Map<string, string list>
        }

    member x.Action = x.Command
    member x.Has name = x.Values.ContainsKey name
    member x.All name = x.Values.TryFind name |> Option.defaultValue []

    member x.Value name =
        match x.All name with
        | [ value ] -> value
        | _ -> reject $"Для {x.Command} укажите одно значение -{name}."

    member x.Default name fallback = if x.Has name then x.Value name else fallback
    member x.Path name = x.Value name |> full
    member x.OptionalPath name = if x.Has name then Some(x.Path name) else None

    member x.Mode =
        match (x.Default "uimode" "Live").ToLowerInvariant() with
        | "live" -> Live
        | "quiet" -> Quiet
        | "shared" -> Shared
        | _ -> reject "Выберите режим Live, Quiet или Shared."

    member x.Timeout =
        let seconds = x.Default "timeoutsec" "120" |> positiveId "TimeoutSec"
        require (seconds <= Int32.MaxValue / 1000) "TimeoutSec ограничен 2147483 секундами ожидания события COM."
        TimeSpan.FromSeconds(float seconds)

    member x.Scratch = x.Default "scratch" "work" |> full

    member x.List name =
        x.All name
        |> List.collect (fun arg -> arg.Split(',', StringSplitOptions.TrimEntries) |> Array.toList)

    member x.Ids name = x.List name |> List.map (positiveId name)

    member x.NewView =
        let fresh = x.Has "newview"
        require (not fresh || x.Mode = Live) "Новая вкладка доступна только в режиме Live."
        fresh

    member x.Check allowed =
        for k in x.Values.Keys do
            require (List.contains k allowed) $"Параметр -{k} неприменим к {x.Command}."

        if x.Has "path" then
            let path = x.Path "path"

            require
                (File.Exists path
                 && same (Path.GetExtension path |> nonNull "Путь не задан.") ".lir")
                "Нужен файл .lir."

        if x.Has "refresh" then
            require (x.Mode = Live) "Обновление кеша доступно только в Live."

        if x.Action = "focus" then
            require
                ([ "loadcase"; "selectnodes"; "selectelements"; "clearselection" ]
                 |> List.exists x.Has)
                "Выберите загружение или объекты для показа."

        if x.Has "tableids" then
            require (x.Ids "tableids" |> List.forall (fun n -> n >= 2 && n <= 32)) "Допустимы номера таблиц 2–32."

    member x.CheckSession running =
        if x.Action = "focus" || x.Action = "sync" then
            require running "Для команды нужна уже открытая рабочая вкладка. Программа не запускалась."

    static member Parse(argv: string array) =
        require (argv.Length > 0) "Нужна команда. Список команд доступен через lira help."

        let flags =
            Set.ofList
                [
                    "newview"
                    "archive"
                    "report"
                    "reactions"
                    "snapshot"
                    "patch"
                    "includeunsaved"
                    "clearselection"
                    "refresh"
                    "dryrun"
                    "skipreactions"
                ]

        let mutable options = Map.empty
        let mutable i = 1

        while i < argv.Length do
            let token = argv[i]
            require (token.StartsWith('-')) $"Неожиданный аргумент «{token}»."

            require
                (Text.RegularExpressions.Regex.IsMatch(token, @"\A-{1,2}[A-Za-z]+(?:-[A-Za-z]+)*\z"))
                $"Недопустимое имя параметра {token}."

            let key = token.Replace("-", "").ToLowerInvariant()
            require (key <> "" && not (Map.containsKey key options)) $"Неизвестный или повторный аргумент {token}."
            i <- i + 1
            let start = i

            while i < argv.Length && not (argv[i].StartsWith('-')) do
                i <- i + 1

            if flags.Contains key then
                require (start = i) $"Ключ {token} не принимает значений."
            else
                require
                    (start < i
                     && argv[start .. i - 1] |> Array.forall (String.IsNullOrWhiteSpace >> not))
                    $"Нет значения {token}."

                if not (List.contains key [ "spec"; "selectnodes"; "selectelements"; "tableids"; "combinations" ]) then
                    require (start + 1 = i) $"Лишние значения {token}."

            options <- Map.add key (argv[start .. i - 1] |> Array.toList) options

        { Command = argv[0].ToLowerInvariant(); Values = options }
