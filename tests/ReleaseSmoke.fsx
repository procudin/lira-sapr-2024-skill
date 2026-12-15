// Проверяем доставленный ZIP из нового каталога, без запуска ЛИРЫ и без файлов сборки рядом с exe.
open System
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Runtime.InteropServices.ComTypes
open System.Text
open System.Text.Json

let private require condition message =
    if not condition then
        failwith message

// COM вызывает методы по позиции в таблице. Если Trim удалит даже неиспользуемый
// EnumConnectionPoints, подписка на события решателя попадёт в другой метод.
let verifyEventInterfaces path =
    use pe = new PEReader(File.OpenRead path)
    let reader = pe.GetMetadataReader()

    for contract in [ typeof<IConnectionPointContainer>; typeof<IConnectionPoint> ] do
        let definition =
            reader.TypeDefinitions
            |> Seq.map reader.GetTypeDefinition
            |> Seq.find (fun row ->
                reader.GetString(row.Namespace) = nonNull contract.Namespace
                && reader.GetString(row.Name) = contract.Name)

        let expected = contract.GetMethods() |> Array.sortBy _.MetadataToken |> Array.map _.Name

        let actual =
            definition.GetMethods()
            |> Seq.map (fun methodId -> reader.GetString(reader.GetMethodDefinition(methodId).Name))
            |> Seq.toArray

        require
            (actual = expected)
            $"Обрезан интерфейс событий COM {contract.Name}. Найдено {actual.Length} из {expected.Length} методов."

let private run cwd exe args =
    let start =
        ProcessStartInfo(exe, WorkingDirectory = cwd, UseShellExecute = false, RedirectStandardOutput = true)

    start.StandardOutputEncoding <- Encoding.UTF8

    for arg in args do
        start.ArgumentList.Add arg

    use child = new Process(StartInfo = start)
    require (child.Start()) $"Не удалось запустить {exe}."
    let output = child.StandardOutput.ReadToEnd()
    child.WaitForExit()
    require (child.ExitCode = 0) $"Сбой команды {List.head args}. {output}"
    use data = JsonDocument.Parse output
    data.RootElement.Clone()

let verify version fixture (archive: string) sandbox =
    let cwd = Path.Combine(sandbox, "Проверка релиза")
    ZipFile.ExtractToDirectory(archive, cwd)
    let skill = Path.Combine(cwd, "lira-sapr-2024")
    let path name = Path.Combine(skill, name)

    for item in [ "SKILL.md"; "LICENSE"; "bin/NOTICE.txt"; "references/live.md"; "references/study-hinged.json" ] do
        require (File.Exists(path item)) $"В комплекте нет {item}."

    let notice = File.ReadAllText(path "bin/NOTICE.txt")
    require (notice.Contains("FSharp.Core/") && notice.Contains("The MIT License")) "Не хватает сведений о лицензиях."

    let cli = run cwd (path "bin/lira.exe")
    let help = cli [ "help" ]
    require (help.GetProperty("skillVersion").GetString() = version) "Не совпала версия скилла."
    require (help.GetProperty("builtInComEnabled").GetBoolean()) "Сборка отключила встроенный COM."

    let model = Path.Combine(cwd, "Рама")
    let job = cli [ "study"; "-Spec"; path "references/study-hinged.json"; "-OutDir"; model; "-DryRun" ]
    require (job.GetProperty("status").GetString() = "prepared") "Рама не подготовлена."
    let plan = cli [ "validate-loads"; "-Spec"; Path.Combine(model, "loads.json") ]
    require (plan.GetProperty("status").GetString() = "valid") "Ошибка в плане нагрузки."

    let counts command =
        let report = cli [ command; "-ResultsDir"; fixture ]
        require (report.GetProperty("status").GetString() = "ok") $"Ошибка команды {command}."
        let fields = report.GetProperty("counts")
        fun (key: string) -> fields.GetProperty(key).GetInt32()

    let check = counts "check"
    require (check "rsu_comparisons" = 910 && check "comparisons" = 1375) "Потеряны сравнения РСУ или РСН."
    require (check "rsu_mismatches" = 0 && check "mismatches" = 0) "Расхождения в сочетаниях."
    let reactions = counts "reactions"
    require (reactions "supports" = 2 && reactions "failed_groups" = 0) "Ошибка опорных реакций."

    let html = Path.Combine(cwd, "Отчёт.html")
    cli [ "report"; "-ResultsDir"; fixture; "-OutFile"; html ] |> ignore
    require (File.ReadAllText(html).Contains("<canvas")) "Не найден встроенный просмотрщик."
