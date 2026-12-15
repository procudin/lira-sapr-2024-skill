namespace Lira.Cli

open System
open System.Diagnostics
open System.IO
open System.Text
open System.Threading
open Lira
open Lira.Com
open Lira.IO
open Lira.IO.Files

module Quiet =
    let private jobPath name =
        Desktop.verifyName name
        Environment.CurrentDirectory </> "work" </> "lira24_jobs" </> (name + ".json")

    let requested (options: Options) =
        options.Mode = Quiet
        && not (options.Has "dryrun")
        && List.contains options.Action [ "inspect"; "create"; "edit"; "loads"; "read-loads"; "solve"; "study" ]

    let worker name digest commands =
        Desktop.confirm name
        let path = jobPath name
        let output = path + ".out"

        try
            use stream = File.Open(path, FileMode.Open, FileAccess.Read, FileShare.Read)
            require (hashStream stream = digest) "Задание изменилось после отправки."
            stream.Position <- 0L
            use reader = new StreamReader(stream, UTF8Encoding(false, true))

            let options =
                reader.ReadToEnd()
                |> J.parse
                |> J.asArray
                |> Array.map J.asString
                |> Options.Parse

            require (requested options) "Неизвестный сценарий фонового запуска."
            let result = commands options
            J.save output (Obj [ "reply", result ])
            0
        with ex ->
            J.save output (Obj [ "error", Str(errorText ex) ])
            1

    /// Сохраняем код и диагностику анализа, если решатель ещё занят и закрывать его нельзя.
    let outcome running path (reply: Json) =
        let session = reply["session"]
        let result = J.set "session" (J.set "closed" (Bool(not running)) session) reply

        if not running && not (J.has "releaseError" session) then
            result
        else
            let pid = J.int "process" session

            let reason =
                J.fallback "releaseError" (Str "Служебное окно не закрылось.") session
                |> J.asString

            let next =
                match J.tryGet "status" reply with
                | Some(Str("failed" | "timeout" | "stopped" | "incomplete") as status) -> status
                | _ -> Str "incomplete"

            let message =
                if running then
                    $"{reason} Сеанс ЛИРЫ {pid} ещё не завершился. Не запускайте дубликат."
                else
                    reason

            J.update [ "status", next; "error", Str message; "job", Str path ] result

    let private response (install: Installation) path code =
        let output = path + ".out"
        require (File.Exists output) $"Нет ответа фонового процесса, код {code}. {path}"
        let data = J.read output

        match J.tryGet "error" data with
        | Some(Str message) -> reject $"Фоновая ЛИРА. {message} {path}"
        | _ -> require (code = 0) $"Неожиданный код исполнителя {code}. {path}"

        let reply = data["reply"]
        let session = reply["session"]

        if J.str "mode" session = "Offline" then
            reply
        else
            let pid, start = J.int "process" session, J.str "start" session

            let running () =
                Installation.instances install
                |> Array.exists (fun x -> x.Pid = pid && x.Started = start)

            let watch = Stopwatch.StartNew()

            if not (J.has "releaseError" session) then
                while running () && watch.Elapsed.TotalSeconds < 10. do
                    Thread.Sleep 180

            outcome (running ()) path reply

    let private start argv (options: Options) =
        use guard = new Mutex(false, @"Local\CodexLiraSapr2024Job")

        let held =
            try
                guard.WaitOne(0)
            with :? AbandonedMutexException ->
                true

        require held "Другая фоновая операция уже выполняется."

        try
            let install = Installation.detect ()
            Desktop.requireFree (Installation.instances install)
            let name = "LiraJob_" + Guid.NewGuid().ToString("N")
            let path = jobPath name

            let count =
                if options.Action = "study" then
                    (options.All "spec").Length
                else
                    1

            let timeout =
                TimeSpan.FromSeconds(min 4294967. (100. + (60. + 5. * options.Timeout.TotalSeconds) * float count))

            ensureDir (parent path)
            J.save path (J.strings argv)
            let code = Desktop.start name (hash path) timeout
            let result = response install path code

            if not (J.has "job" result) then
                File.Delete(path + ".out")
                File.Delete path

            result
        finally
            guard.ReleaseMutex()

    let dispatch argv commands =
        let options = Options.Parse argv

        if not (requested options) then
            commands options
        elif
            options.Action = "study"
            && (Installation.instances (Installation.detect ())).Length > 0
        then
            // Сохраняем подготовленные входные файлы без обращения к открытому сеансу.
            commands options
        else
            start argv options
