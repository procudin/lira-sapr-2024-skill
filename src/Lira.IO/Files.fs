namespace Lira.IO

open System
open System.IO
open System.Text.RegularExpressions
open System.Security.Cryptography
open Lira

module Files =
    let (</>) (folder: string) (file: string) = Path.Combine(folder, file)
    let parent (path: string) = Path.GetDirectoryName path |> nonNull $"Нет каталога для {path}."
    let stem (path: string) = Path.GetFileNameWithoutExtension path |> nonNull "Имя файла не задано."
    let leaf (path: string) = Path.GetFileName path |> nonNull "Путь не задан."
    let full (path: string) = Path.GetFullPath path
    let same (a: string) (b: string) = String.Equals(a, b, StringComparison.OrdinalIgnoreCase)
    let fresh path = require (not (Path.Exists path)) $"Путь уже существует. Выберите новое имя вместо {path}."

    let newFolder path =
        fresh path
        Directory.CreateDirectory path |> ignore
        path

    let ensureDir path = Directory.CreateDirectory path |> ignore
    let guid () = Guid.NewGuid().ToString("N").Substring(0, 12)
    let hashStream (data: Stream) = SHA256.HashData(data) |> Convert.ToHexString

    let hash path =
        use input = File.OpenRead path
        hashStream input

    let verifyHash path expected reason = require (File.Exists path && same (hash path) expected) reason

    let copy source digest destination =
        ensureDir (parent destination)
        File.Copy(source, destination, false)
        File.SetAttributes(destination, FileAttributes.Normal)
        verifyHash destination digest "Содержимое копии изменилось во время чтения."

    let checkTarget (dirs: Paths) (file: string) =
        require (same (Path.GetExtension file |> nonNull "Путь не задан.") ".lir") "Укажите новый файл .lir."
        let name = stem file

        require
            (Regex.IsMatch(name, @"\A[\p{L}0-9_-][\p{L}0-9 _-]{0,29}\z")
             && not (name.EndsWith(' ')))
            "Имя копии должно содержать 1–30 букв, цифр, пробелов, дефисов или подчёркиваний."

        fresh file
        let dir = parent file

        if Directory.Exists dir then
            require
                (Directory.EnumerateFiles(dir, name + "_Backup*.~lir") |> Seq.isEmpty)
                $"Уже есть резервная копия {name}."

        for path in [ dirs.Work; dirs.Data ] do
            require (Directory.Exists path) $"Недоступен каталог ЛИРЫ {path}."

            let conflict =
                Regex("^" + Regex.Escape(name) + @"(?:[.#]|_(?:01c?|24|25|pv)\.)", RegexOptions.IgnoreCase)

            let free =
                Directory.EnumerateFileSystemEntries(path, name + "*")
                |> Seq.forall (fun p -> not (conflict.IsMatch(leaf p)))

            require free $"Для {name} уже имеются файлы в папках ЛИРЫ. Выберите другое имя."

    let checkResults file directory =
        require
            (not (same (parent file) (Path.TrimEndingDirectorySeparator(directory: string))))
            "Папка результатов должна быть отдельной от папки выходного .lir."

        if Path.Exists directory then
            require
                (Directory.Exists directory
                 && Directory.EnumerateFileSystemEntries(directory) |> Seq.isEmpty)
                "Папка результатов должна быть пустой."
