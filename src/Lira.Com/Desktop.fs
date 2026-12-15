namespace Lira.Com

open System
open System.ComponentModel
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Lira

/// Отдельный рабочий стол для явно запрошенного режима Quiet.
/// Рабочий стол пользователя не переключается. Код не закрывает процессы принудительно.
module Desktop =
    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type private Startup =
        val mutable Size: int
        val mutable Reserved: nativeint
        val mutable Desktop: nativeint
        val mutable Title: nativeint
        val mutable X: int
        val mutable Y: int
        val mutable Width: int
        val mutable Height: int
        val mutable CharsX: int
        val mutable CharsY: int
        val mutable Attribute: int
        val mutable Flags: int
        val mutable Show: int16
        val mutable ReservedCount: int16
        val mutable Data: nativeint
        val mutable Input: nativeint
        val mutable Output: nativeint
        val mutable Error: nativeint

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type private Child =
        val mutable Process: nativeint
        val mutable Thread: nativeint
        val mutable Pid: int
        val mutable Tid: int

    type private Callback = delegate of nativeint * nativeint -> bool

    [<DllImport("user32.dll", CharSet = CharSet.Unicode, SetLastError = true)>]
    extern nativeint private CreateDesktopW(
        string name,
        nativeint device,
        nativeint mode,
        uint32 flags,
        uint32 access,
        nativeint attributes
    )

    [<DllImport("user32.dll")>]
    extern bool private CloseDesktop(nativeint desk)

    [<DllImport("user32.dll")>]
    extern nativeint private GetThreadDesktop(uint32 id)

    [<DllImport("kernel32.dll")>]
    extern uint32 private GetCurrentThreadId()

    [<DllImport("user32.dll", CharSet = CharSet.Unicode, SetLastError = true)>]
    extern bool private GetUserObjectInformationW(nativeint obj, int index, StringBuilder buffer, int bytes, int& needed)

    [<DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)>]
    extern bool private CreateProcessW(
        string exe,
        StringBuilder args,
        nativeint processAttr,
        nativeint threadAttr,
        bool inheritHandles,
        int flags,
        nativeint env,
        string cwd,
        Startup& startup,
        Child& child
    )

    [<DllImport("kernel32.dll")>]
    extern bool private CloseHandle(nativeint handle)

    [<DllImport("kernel32.dll", SetLastError = true)>]
    extern uint32 private WaitForSingleObject(nativeint handle, uint32 ms)

    [<DllImport("kernel32.dll", SetLastError = true)>]
    extern bool private GetExitCodeProcess(nativeint handle, int& code)

    [<DllImport("user32.dll")>]
    extern bool private EnumDesktopWindows(nativeint desk, Callback callback, nativeint arg)

    [<DllImport("user32.dll")>]
    extern uint32 private GetWindowThreadProcessId(nativeint handle, int& pid)

    [<DllImport("user32.dll", CharSet = CharSet.Unicode)>]
    extern int private GetWindowTextW(nativeint handle, StringBuilder buffer, int size)

    [<DllImport("user32.dll", CharSet = CharSet.Unicode)>]
    extern int private GetClassNameW(nativeint handle, StringBuilder buffer, int size)

    let private winError () = raise (Win32Exception(Marshal.GetLastWin32Error()))
    let private desktop () = GetThreadDesktop(GetCurrentThreadId())

    let current () =
        let name = StringBuilder(512)
        let mutable needed = 0

        if not (GetUserObjectInformationW(desktop (), 2, name, name.Capacity * 2, &needed)) then
            winError ()

        name.ToString()

    let verifyName (name: string) =
        require (Regex.IsMatch(name, @"\ALiraJob_[a-f0-9]{32}\z")) "Ожидалось внутреннее имя фонового запроса."

    let confirm name =
        verifyName name
        require (name = current ()) "Фоновый рабочий стол не подтверждён."

    let private windows desk =
        let items = ResizeArray<int * string * string>()

        let visit =
            Callback(fun handle _ ->
                let mutable pid = 0
                GetWindowThreadProcessId(handle, &pid) |> ignore
                let title, kind = StringBuilder(260), StringBuilder(128)
                GetWindowTextW(handle, title, title.Capacity) |> ignore
                GetClassNameW(handle, kind, kind.Capacity) |> ignore
                items.Add(pid, kind.ToString(), title.ToString())
                true)

        EnumDesktopWindows(desk, visit, 0n) |> ignore
        items.ToArray()

    let private onThisDesktop (owner: Instance) =
        windows (desktop ())
        |> Array.exists (fun (pid, kind, title) ->
            pid = owner.Pid
            && kind.StartsWith("Afx:", StringComparison.Ordinal)
            && Regex.IsMatch(title, @"(?:ЛИРА|LIRA).*2024", RegexOptions.IgnoreCase))

    let requireFree (instances: Instance array) =
        require (instances.Length = 0) "ЛИРА-САПР 2024 уже запущена. Фоновая операция не подключалась к открытому окну."

    // Сеанс может остаться занят после остановки или тайм-аута анализа.
    let executeOwned execute finish =
        let close () =
            try
                finish ()
                None
            with ex ->
                Some(errorText ex)

        let result =
            try
                execute ()
            with ex ->
                match close () with
                | None -> reraise ()
                | Some msg -> reject $"{errorText ex} Завершение сеанса. {msg}"

        result, close ()

    let runOwned install execute =
        verifyName (current ())
        requireFree (Installation.instances install)
        let session = Session.Connect install
        let app = session :> ISession
        let watch = Stopwatch.StartNew()

        let rec waitForOwner () =
            match Installation.instances install with
            | [| owner |] when onThisDesktop owner -> owner
            | _ when watch.Elapsed.TotalSeconds < 10. ->
                Thread.Sleep 140
                waitForOwner ()
            | _ -> reject "Не подтверждено собственное окно ЛИРЫ на отдельном рабочем столе."

        let owner = waitForOwner ()

        let ensureOwner () =
            match Installation.instances install with
            | [| x |] when owner.Pid = x.Pid && owner.Started = x.Started && onThisDesktop owner ->
                require (app.Documents.Length = 0) $"В фоновом сеансе есть открытый документ. Процесс {owner.Pid}."
            | _ -> reject "Сменился процесс ЛИРЫ. Завершение сеанса отменено."

        ensureOwner ()

        let result, warning =
            executeOwned (fun () -> execute owner app) (fun () ->
                ensureOwner ()
                session.ReleaseOwned())

        owner, result, warning

    /// Передаются только одноразовое имя и SHA-256 запроса. Пути и значения опций читаются из JSON.
    let start name (digest: string) (timeout: TimeSpan) =
        verifyName name
        require (Regex.IsMatch(digest, @"\A[A-F0-9]{64}\z")) "Неверная подпись задания."
        let exe = Environment.ProcessPath |> nonNull "Нет пути к обработчику."

        require
            (Path.IsPathFullyQualified exe
             && not (exe.Contains('"'))
             && String.Equals(Path.GetFileName exe, "lira.exe", StringComparison.OrdinalIgnoreCase))
            "Для Quiet запустите lira.exe."

        let desk = CreateDesktopW(name, 0n, 0n, 0u, 0xC3u, 0n)

        if desk = 0n then
            winError ()

        try
            let mutable si = Startup()
            let mutable pi = Child()
            si.Size <- Marshal.SizeOf<Startup>()
            si.Flags <- 1
            si.Desktop <- Marshal.StringToHGlobalUni name

            try
                let command = StringBuilder($"\"{exe}\" --isolated-worker {name} {digest}")

                if
                    not (
                        CreateProcessW(
                            exe,
                            command,
                            0n,
                            0n,
                            false,
                            0x08000000,
                            0n,
                            Environment.CurrentDirectory,
                            &si,
                            &pi
                        )
                    )
                then
                    winError ()
            finally
                Marshal.FreeHGlobal si.Desktop

            try
                let wait = WaitForSingleObject(pi.Process, uint32 (min 4294967294. timeout.TotalMilliseconds))

                if wait = 258u then
                    let dialogs =
                        windows desk
                        |> Array.choose (fun (_, kind, title) -> if kind = "#32770" then Some title else None)
                        |> String.concat ", "

                    reject $"Истекло ожидание исполнителя {pi.Pid}. Проверьте состояние операции. {dialogs}"

                let mutable code = 0

                if wait <> 0u || not (GetExitCodeProcess(pi.Process, &code)) then
                    winError ()

                code
            finally
                CloseHandle pi.Thread |> ignore
                CloseHandle pi.Process |> ignore
        finally
            CloseDesktop desk |> ignore
