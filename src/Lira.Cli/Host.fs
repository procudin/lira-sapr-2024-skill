namespace Lira.Cli

open System
open System.Threading
open Lira
open Lira.IO
open Lira.Com

module Host =
    let exclusive f =
        use mutex = new Mutex(false, @"Local\CodexLiraSapr2024Com")

        let acquired =
            try
                mutex.WaitOne(0)
            with :? AbandonedMutexException ->
                true

        require acquired "Идёт другая операция навыка ЛИРА-САПР 2024."

        try
            f ()
        finally
            mutex.ReleaseMutex()

    let private instance (install: Installation) mode =
        let instances = Installation.instances install
        require (instances.Length = 1) "Ожидался один доступный процесс ЛИРА-САПР 2024."
        let owner = instances[0]

        require
            (mode <> Live || owner.Window <> 0L)
            "ЛИРА-САПР 2024 занята другим сеансом или ещё запускается. Окно не переключалось."

        owner

    let requireReady visible enabled =
        require visible "ЛИРА запущена без доступного окна. Проверьте её состояние, прежде чем продолжать."
        require enabled "Окно ЛИРЫ заблокировано. Завершите работу с открытым диалогом и повторите status."

    let context mode scratch timeout install app =
        {
            App = app
            Install = install
            Mode = mode
            Owner = instance install mode
            Scratch = scratch
            Timeout = timeout
            Root = Environment.CurrentDirectory
            Notes = ResizeArray()
        }

    let status mode =
        let install = Installation.detect ()
        let current = Installation.instances install
        let running = current.Length > 0
        let visible = current.Length = 1 && current[0].Window <> 0L
        let blocked = visible && not (Installation.available current[0])

        let baseInfo =
            Obj
                [
                    "action", Str "status"
                    "version", Str install.Version
                    "mode", Str(string mode)
                    "progId", Str install.ProgId
                    "executable", Str install.Exe
                    "running", Bool running
                    "visible", Bool visible
                    "blocked", Bool blocked
                    "isolatedReady", Bool(not running)
                    "processes", J.ints (current |> Array.map _.Pid)
                    "workDirectory", Str install.Paths.Work
                    "dataDirectory", Str install.Paths.Data
                ]

        if not visible || blocked || mode = Quiet then
            baseInfo
            |> J.update [ "units", Null; "documents", (if running then Null else J.empty) ]
        else
            let ctx = context mode "" TimeSpan.Zero install (Session.Connect install)

            baseInfo
            |> J.update
                [ "documents", Live.describe ctx; "units", J.units ctx.App.Units; "window", Long ctx.Owner.Window ]

    let connect (options: Options) execute =
        let mode, scratch, timeout = options.Mode, options.Scratch, options.Timeout
        let install = Installation.detect ()

        if mode = Quiet then
            let owner, result, warning =
                Desktop.runOwned install (fun owner app ->
                    let ctx =
                        {
                            App = app
                            Install = install
                            Owner = owner
                            Mode = mode
                            Root = Environment.CurrentDirectory
                            Scratch = scratch
                            Timeout = timeout
                            Notes = ResizeArray()
                        }

                    execute ctx)

            let count =
                if options.Action = "study" then
                    (options.All "spec").Length
                else
                    1

            let session =
                Obj
                    [
                        "mode", Str "Quiet"
                        "isolated", Bool true
                        "process", Int owner.Pid
                        "start", Str owner.Started
                        "closed", Bool false
                        "requests", Int count
                        match warning with
                        | Some text -> "releaseError", Str text
                        | None -> ()
                    ]

            J.set "session" session result
        else
            let running = (Installation.instances install).Length > 0
            options.CheckSession running

            if running then
                let owner = instance install mode
                requireReady (owner.Window <> 0L) (Installation.available owner)

            let ctx = context mode scratch timeout install (Session.Connect install)
            requireReady (ctx.Owner.Window <> 0L) (Installation.available ctx.Owner)
            execute ctx
