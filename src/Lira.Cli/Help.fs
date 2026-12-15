namespace Lira.Cli

open System
open Lira
open Lira.IO

module Help =
    let describe () =
        let version =
            typeof<Options>.Assembly.GetName().Version
            |> nonNull "Нет номера сборки скилла."

        // Без явного переключателя обычный CoreCLR в Windows поддерживает COM по умолчанию.
        let comEnabled =
            match AppContext.TryGetSwitch "System.Runtime.InteropServices.BuiltInComInterop.IsSupported" with
            | true, enabled -> enabled
            | _ -> OperatingSystem.IsWindows()

        let usage =
            [
                "status", "[-UiMode Live|Quiet|Shared]"
                "open", "-Path model.lir [-NewView]"
                "inspect", "-Path model.lir [-TableIds 2,3,4,9,10,25] [-Refresh] [-NewView]"
                "focus", "-Path model.lir [-LoadCase n] [-ClearSelection] [-SelectNodes 1,2] [-SelectElements 3,4]"
                "sync", "-Path LV_....lir [-IncludeUnsaved] [-OutFile new.lir] [-ResultsDir folder]"
                "validate", "-Spec model.json [-Patch]"
                "validate-loads", "-Spec loads.json"
                "create", "-Spec model.json -OutFile new.lir [-NewView]"
                "edit", "-Path model.lir -Spec patch.json -OutFile new.lir [-NewView]"
                "read-loads",
                "-Path model.lir [-OutFile plan.json] [-ExportUnits tf|kN] [-ResultsDir folder] [-NewView]"
                "export-plan", "-ResultsDir folder -OutFile plan.json [-ExportUnits tf|kN]"
                "loads", "-Path model.lir -Spec loads.json -OutFile new.lir [-NewView]"
                "grid", "-Spec grid.json -OutDir folder"
                "slab", "-Spec slab.json -OutDir folder"
                "profiles", "-Family square|rectangular|pipe [-Prefix text]"
                "audit", "-Spec model.json"
                "study",
                "-Spec study.json [second.json ...] -OutDir folder [-Name name] [-DryRun] [-Archive] [-SkipReactions] [-NewView]"
                "solve",
                "-Path model.lir -OutFile new.lir -ResultsDir folder [-Spec loads.json] [-Combinations rsu,rsn] [-Snapshot] [-Report] [-Reactions] [-Archive] [-NewView]"
                "check", "-ResultsDir folder [-Spec plan.json]"
                "reactions", "-ResultsDir folder"
                "report", "-ResultsDir folder -OutFile report.html"
            ]

        Obj
            [
                "action", Str "help"
                "skillVersion", Str(version.ToString 3)
                "builtInComEnabled", Bool comEnabled
                "product", Str "ЛИРА-САПР 2024 x64"
                "arguments",
                Str
                    "lira.exe <команда> [параметры]. Допустимы -OutFile и --out-file. Выходные файлы должны быть новыми."
                "commands", Obj(usage |> List.map (fun (name, args) -> name, Str args))
                "ui",
                Str
                    "По умолчанию Live. Для изолированного расчёта по явной просьбе используйте -UiMode Quiet при закрытой ЛИРЕ. -TimeoutSec по умолчанию 120."
                "exitCodes",
                Obj
                    [
                        "0", Str "ok, valid, prepared или запрос сведений"
                        "1", Str "ошибка или незавершённый расчёт"
                        "2", Str "review"
                    ]
            ]
