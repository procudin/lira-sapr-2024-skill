namespace Lira.Tests

open System
open System.IO
open Xunit
open Lira
open Lira.IO

type Folder() =
    let dir = Directory.CreateTempSubdirectory("LiraTest_")
    member _.Path = dir.FullName
    member _.File name = Path.Combine(dir.FullName, name)

    interface IDisposable with
        member _.Dispose() = dir.Delete(true)

[<AutoOpen>]
module Support =
    let examplePath name = Path.Combine(AppContext.BaseDirectory, "examples", name)
    let example name = examplePath name |> J.read

    let cli (folder: Folder) args =
        let start =
            Diagnostics.ProcessStartInfo(
                "dotnet",
                UseShellExecute = false,
                WorkingDirectory = folder.Path,
                RedirectStandardOutput = true,
                StandardOutputEncoding = Text.Encoding.UTF8
            )

        start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "lira.dll"))

        for arg in args do
            start.ArgumentList.Add arg

        use child = Diagnostics.Process.Start start |> nonNull "Не запустилась команда навыка."
        let stdout = child.StandardOutput.ReadToEndAsync()
        Assert.True(child.WaitForExit(30000), "Автономная команда не ответила за 30 секунд.")
        let response = stdout.GetAwaiter().GetResult()
        child.ExitCode, J.parse response

    let equal expected actual = Assert.True((expected = actual), sprintf "Ожидалось %A, получено %A." expected actual)

    let refused (reason: string) f =
        let ex = Assert.Throws<Rejected>(fun () -> f () |> ignore)
        Assert.Contains(reason, errorText ex)
