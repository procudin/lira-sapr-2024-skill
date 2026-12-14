# Для подключения через dot-source из PowerShell 7 x64. Работать только с копией.

function New-LiraAnalysisEvents {
    if (-not ('Lira2024.AnalysisEvents' -as [type])) {
        Add-Type -WarningAction SilentlyContinue -TypeDefinition @'
using System;
using System.Collections.Concurrent;
using System.Runtime.InteropServices;
namespace Lira2024 {
    public sealed class AnalysisEvents {
        // _ILiraApplicationEvents из библиотеки типов ЛИРА-САПР 2024.
        private readonly Guid iid = new Guid("e924822b-99a9-427a-83c6-78b691ad59c8");
        public readonly ConcurrentQueue<int> Stages = new ConcurrentQueue<int>();
        public volatile int Result = -1;
        public volatile int Halt = -1;
        public void Start(int stage) { Stages.Enqueue(stage); }
        public void Finish(int code) { Result = code; }
        public void Stop(int code) { Halt = code; }
        public void Subscribe(object app) {
            ComEventsHelper.Combine(app, iid, 1, new Action<int>(Start));
            ComEventsHelper.Combine(app, iid, 2, new Action<int>(Finish));
            ComEventsHelper.Combine(app, iid, 3, new Action<int>(Stop));
        }
        public void End(object app) {
            ComEventsHelper.Remove(app, iid, 1, new Action<int>(Start));
            ComEventsHelper.Remove(app, iid, 2, new Action<int>(Finish));
            ComEventsHelper.Remove(app, iid, 3, new Action<int>(Stop));
        }
    }
}
'@
    }
    [Lira2024.AnalysisEvents]::new()
}

function Get-LiraCsvTypes {
    param([AllowEmptyCollection()][ValidateSet('rsu','rsn')][string[]]$Combinations=@())
    # 5 и 6 — по загружениям, 8 — расчётные РСУ, 23 и 58 — перемещения и расчётные усилия по РСН.
    5
    6
    if ('rsu' -in $Combinations) { 8 }
    if ('rsn' -in $Combinations) { 23; 58 }
}

function Copy-LiraAnalysisResults {
    param(
        [string]$WorkDir, [string]$Stem, [string]$Destination,
        [AllowEmptyCollection()][ValidateSet('rsu','rsn')][string[]]$Combinations=@()
    )
    $required = [int[]]@(Get-LiraCsvTypes -Combinations $Combinations)
    $log = Join-Path $WorkDir ("${Stem}_01.$Stem")
    $source = Join-Path $WorkDir "$Stem.DOCS\AUTORES"
    $result = [ordered]@{protocol=$null; files=@(); protocolOk=$false; csvTypes=@()}
    if ([IO.File]::Exists($log)) {
        $target = Join-Path $Destination 'protocol.txt'
        [IO.File]::Copy($log, $target, $false)
        $result.protocol = $target
        $result.protocolOk = [IO.File]::ReadAllText($target) -match '(?im)^\s*Расч[её]т успешно заверш[её]н[.!]?\s*$'
    }
    if ([IO.Directory]::Exists($source)) {
        foreach ($file in Get-ChildItem -LiteralPath $source -File -Filter '*.full.csv' -ErrorAction Stop) {
            if ($file.Name -notmatch '\.(5|6|8|23|58)(?:_[1-9]\d*)?\.full\.csv$') { continue }
            $type = [int]$Matches[1]
            if ($type -notin $required) { continue }
            # В РСУ Code бывает пустым. Строки заголовков, разделы 1;1-S; и таблицы _0 не учитываем.
            foreach ($line in [IO.File]::ReadLines($file.FullName, [Text.Encoding]::UTF8)) {
                if ($line -notmatch '^\s*\d+;\s*\d+;' -and
                    !($type -in 8,23,58 -and $line -match '^\s*\d+;\s*;\s*\d+;[^;\r\n]+;')) { continue }
                $target = Join-Path $Destination $file.Name
                [IO.File]::Copy($file.FullName, $target, $false)
                $result.files += $target
                if ($type -notin $result.csvTypes) { $result.csvTypes += $type }
                break
            }
        }
    }
    # Сопутствующие исходные данные РСУ и РСН. У этих двух файлов разная кодировка.
    if ([IO.Directory]::Exists($source) -and $Combinations.Count) {
        foreach ($file in Get-ChildItem -LiteralPath $source -Filter '*.csv' -File -ErrorAction Stop) {
            if ($file.Name -notmatch '\.(39|48)_1\.csv$') { continue }
            $kind = [int]$Matches[1]
            if (($kind -eq 39 -and 23 -notin $required) -or ($kind -eq 48 -and 8 -notin $required)) {continue}
            $enc=if ($kind -eq 48){[Text.Encoding]::GetEncoding(1251)}else{[Text.Encoding]::UTF8}
            $body=[IO.File]::ReadAllText($file.FullName,$enc).Replace([string][char]0,'').Replace([string][char]0xFEFF,'')
            $target=Join-Path $Destination $file.Name
            if (Test-Path -LiteralPath $target) { throw "Файл уже существует $target" }
            [IO.File]::WriteAllText($target,$body,[Text.UTF8Encoding]::new($true))
            $result.files += $target
        }
    }
    $result.missingCsvTypes = @($required | Where-Object { $_ -notin $result.csvTypes })
    [pscustomobject]$result
}

function Invoke-LiraAnalysis {
    # Вызывающий код открывает под новым именем копию, не оригинал.
    [CmdletBinding()]
    param(
        [Parameter(Mandatory)]$App,
        [Parameter(Mandatory)]$Document,
        [Parameter(Mandatory)][string]$Path,
        [Parameter(Mandatory)][string]$ResultsDir,
        [ValidateRange(1,2147483647)][int]$TimeoutSec=120,
        [switch]$KeepOpen,
        [AllowEmptyCollection()][ValidateSet('rsu','rsn')][string[]]$Combinations=@()
    )
    $ErrorActionPreference = 'Stop'
    if($KeepOpen){
        $file = $Path
        $activeFile=$working
        Test-LiraTarget $file
        if((Get-FileHash -LiteralPath $activeFile).Hash -ne $workingHash){throw 'Открытая рабочая копия изменилась.'}
    }else{
        $file = (Get-Item -LiteralPath $Path).FullName
        $activeFile=$file
    }
    if ([IO.Path]::GetExtension($file) -ne '.lir' -or
        $Document.PathName -ne $activeFile -or $App.ActiveDocument.PathName -ne $activeFile) {
        throw 'Для расчёта должна быть активна указанная копия .lir.'
    }
    $stem = [IO.Path]::GetFileNameWithoutExtension($file)
    $wd = $dirs.WorkDirectory
    if (-not [IO.Directory]::Exists($wd)) { throw "Недоступна рабочая папка ЛИРЫ $wd" }
    if ((Test-Path -LiteralPath (Join-Path $wd "${stem}_01.$stem")) -or
        (Test-Path -LiteralPath (Join-Path $wd "$stem.DOCS"))) {
        throw "Для $stem уже есть протокол или таблицы. Используйте новое имя копии."
    }
    $dest = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($ResultsDir)
    $null = [IO.Directory]::CreateDirectory($dest)
    if (Get-ChildItem -LiteralPath $dest -Force | Select-Object -First 1) {
        throw "Папка результатов должна быть пустой. Проверьте $dest"
    }

    $required = [int[]]@(Get-LiraCsvTypes -Combinations $Combinations)
    $result = [ordered]@{
        status='failed'; stages=@(); code=$null; stopCode=$null; protocol=$null
        files=@(); protocolOk=$false; csvTypes=@(); requiredCsvTypes=$required; missingCsvTypes=@(); message=''
    }
    # Без предварительного сброса COM добавляет таблицы к старому списку.
    $Document.SetGenerateCsvTables($false)
    $Document.SetGenerateCsvTables($true, $required)
    [object]$types = $null
    $enabled = $Document.GetGenerateCsvTables([ref]$types)
    if (-not $enabled -or @($types).Count -ne $required.Count -or
        @($required | Where-Object { $_ -notin $types }).Count) {
        throw "ЛИРА не подтвердила список CSV. Запрошены $($required -join ', '), получены $($types -join ', ')."
    }
    if ($App.ActiveDocument.PathName -ne $activeFile -or $Document.PathName -ne $activeFile) {
        throw 'Перед сохранением активный документ изменился. Расчёт отменён.'
    }
    if($KeepOpen -and (Get-FileHash -LiteralPath $activeFile).Hash -ne $workingHash){throw 'Рабочая копия изменилась во время подготовки расчёта.'}
    $Document.Save($false)
    if ($Document.IsModified() -or $Document.PathName -ne $activeFile) {
        throw 'ЛИРА не подтвердила сохранение копии для расчёта.'
    }
    if($KeepOpen){
        # StartAnalysis принимает и неоткрытый файл. Расчёт не заменит активную модель.
        Confirm-View24 $App $Document $activeFile
        $result.liveDigest=(Get-FileHash -LiteralPath $activeFile).Hash
        [IO.File]::Copy($activeFile,$file,$false)
        if($result.liveDigest -ne (Get-FileHash -LiteralPath $file).Hash){throw 'Расчётная копия отличается от рабочей.'}
    }
    $events = New-LiraAnalysisEvents
    try {
        $events.Subscribe($App)
        if (-not $App.StartAnalysis($file)) {
            $result.message = "ЛИРА отклонила запуск. Проверьте $wd\PackageAnalysisLog.TXT"
            return [pscustomobject]$result
        }
        $timer = [Diagnostics.Stopwatch]::StartNew()
        while ($events.Result -lt 0 -and $events.Halt -lt 0 -and $timer.Elapsed.TotalSeconds -lt $TimeoutSec) {
            Start-Sleep -Milliseconds 150
        }
        $result.stages = $events.Stages.ToArray()
        if ($events.Halt -ge 0) { $result.stopCode = $events.Halt }
        if ($events.Result -ge 0) { $result.code = $events.Result }
    } finally {
        $events.End($App)
    }
    if ($null -eq $result.code) {
        if ($null -ne $result.stopCode) {
            $result.status = 'stopped'
            $result.message = 'ЛИРА приостановила расчёт. Проверьте окно программы.'
        } else {
            $result.status = 'timeout'
            $result.message = 'Время ожидания истекло. Расчёт может продолжаться. Не запускайте его повторно до проверки.'
        }
        return [pscustomobject]$result
    }
    $output = Copy-LiraAnalysisResults -WorkDir $wd -Stem $stem -Destination $dest -Combinations $Combinations
    foreach ($field in 'protocol','files','protocolOk','csvTypes','missingCsvTypes') { $result[$field] = $output.$field }
    $missingStages = @(
        if ('rsu' -in $Combinations -and 1 -notin $result.stages) { 'РСУ (1)' }
        if ('rsn' -in $Combinations -and 4 -notin $result.stages) { 'РСН (4)' }
    )
    if ($result.code -eq 2) {
        $result.status = 'stopped'
        $result.message = 'Расчёт остановлен.'
    } elseif ($result.code -ne 0) {
        $result.message = "Ошибка расчёта, код $($result.code). Проверьте протокол."
    } elseif (-not $result.protocolOk -or $result.missingCsvTypes.Count -or $missingStages.Count) {
        $result.status = 'incomplete'
        $result.message = 'Код завершения 0.'
        if (-not $result.protocolOk) { $result.message += ' Протокол не подтверждает успех.' }
        if ($missingStages.Count) { $result.message += " Нет подтверждения стадий расчёта $($missingStages -join ', ')." }
        if ($result.missingCsvTypes.Count) {
            $names = @{5='перемещения';6='усилия';8='расчётные РСУ';23='перемещения РСН';58='усилия РСН'}
            $missing = $result.missingCsvTypes | ForEach-Object { "$($names[$_]) ($_)" }
            $result.message += " Нет непустых таблиц — $($missing -join ', ')."
        }
    } else {
        $result.status = 'ok'
        $result.message = 'Расчёт завершён. Протокол и таблицы сохранены.'
    }
    [pscustomobject]$result
}
