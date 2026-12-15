namespace Lira.Com

open Lira
open System
open System.IO
open System.Diagnostics
open Microsoft.Win32

module Installation =
    [<System.Runtime.InteropServices.DllImport("user32.dll")>]
    extern bool private IsWindowEnabled(nativeint hwnd)

    let available (instance: Instance) = instance.Window <> 0L && IsWindowEnabled(nativeint instance.Window)

    [<Literal>]
    let progId = "LiraSapr.Application.2024"

    let private readKey (root: RegistryKey) (path: string) (key: string) =
        use k = root.OpenSubKey path |> nonNull $"Нет раздела ЛИРА-САПР 2024 {path}."

        match k.GetValue key with
        | :? string as value when value.Trim().Length > 0 -> value.Trim().Trim('"')
        | _ -> reject $"Не задан параметр {key} ЛИРА-САПР 2024 в {path}."

    let detect () =
        require (OperatingSystem.IsWindows() && Environment.Is64BitProcess) "Требуется Windows x64."
        let read path = readKey Registry.ClassesRoot path ""
        let cls = read (progId + @"\CLSID")
        let path = read (@"CLSID\" + cls + @"\LocalServer32")
        let version = FileVersionInfo.GetVersionInfo path

        require
            (version.FileMajorPart = 2024
             && path.EndsWith(@"\x64\LiraSapr.exe", StringComparison.OrdinalIgnoreCase))
            $"Проверьте регистрацию ЛИРА-САПР 2024 x64. {path}"

        let dir = readKey Registry.CurrentUser @"Software\LIRA SAPR\LIRA SAPR 2024\Directories"

        {
            ProgId = progId
            Exe = path
            Version = nonNull "Нет версии ЛИРЫ." version.FileVersion
            Paths = { Work = dir "WorkDirectory"; Data = dir "DataDirectory"; Text = dir "TextDataDirectory" }
        }

    let instances (install: Installation) =
        use self = Process.GetCurrentProcess()

        Process.GetProcessesByName "LiraSapr"
        |> Array.choose (fun p ->
            use proc = p

            try
                if proc.SessionId <> self.SessionId then
                    None
                else
                    let exe = proc.MainModule |> nonNull "Не удалось проверить процесс ЛИРЫ."

                    if not (String.Equals(exe.FileName, install.Exe, StringComparison.OrdinalIgnoreCase)) then
                        None
                    else
                        Some
                            {
                                Pid = proc.Id
                                Started = string (proc.StartTime.ToUniversalTime().Ticks)
                                Window = proc.MainWindowHandle.ToInt64()
                            }
            with :? InvalidOperationException when proc.HasExited ->
                None)
