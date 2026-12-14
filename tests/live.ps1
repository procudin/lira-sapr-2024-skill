#requires -Version 7.2
# Запускать через test_live.py. У каждого сценария отдельный временный каталог.
param(
    [Parameter(Mandatory)][string]$Scenario,
    [ValidateSet('Saved','Unsaved')][string]$Edit,
    [ValidateSet('ok','timeout','stopped')][string]$Status
)
$ErrorActionPreference='Stop'
Set-StrictMode -Version 3
$scripts=Join-Path (Split-Path $PSScriptRoot) 'scripts'
foreach($name in 'tables','live','loads','study-run','sync'){. "$scripts\$name.ps1"}
function Assert-True([bool]$Ok,[string]$Reason){if(!$Ok){throw $Reason}}
function Assert-Blocked([scriptblock]$Run,[string]$Expected) {
    try{& $Run | Out-Null}
    catch{if($_.Exception.Message -notmatch $Expected){throw}; return}
    throw "Не сработала защита. Ожидалось $Expected."
}

# Имитация исходной вкладки Live. Ни один сценарий не подключается к ЛИРЕ.
$live=$true
$Refresh=$false
$notes=[Collections.Generic.List[string]]::new()
$Scratch=(New-Item -ItemType Directory -Path (Join-Path $PWD 'fixture')).FullName
$working=Join-Path $Scratch 'working.lir'
$source=Join-Path $Scratch 'original.lir'
foreach($file in $working,$source){[IO.File]::WriteAllText($file,'original')}
$workingHash=$sourceHash=(Get-FileHash -LiteralPath $working).Hash
$visible=@{process=1;start='42';window=10}
$doc=[pscustomobject]@{PathName=$working;modified=$false;saves=0;SystemLabel=2;Description='';LoadsValsType=0}
$doc|Add-Member -MemberType ScriptMethod -Name IsModified -Value {return $this.modified}
$doc|Add-Member -MemberType ScriptMethod -Name Save -Value {$this.saves++; $this.modified=$false}
$app=[pscustomobject]@{DocumentCount=1;ActiveDocument=$doc;imports=0}
$app|Add-Member -MemberType ScriptMethod -Name ImportFile -Value {$this.imports++;throw 'Unexpected import'}
$cache24=@{created=0;reused=0;units='{}';inputs=$null;tables=[ordered]@{}}

switch ($Scenario) {
    'CachedRead' {
        # Кеш прочитан без временных таблиц, изменённость принадлежит пользователю.
        $doc.modified=$true
        Assert-Blocked {Complete-TableRead24 $app $doc $working $workingHash} 'Вкладка изменилась'
        Assert-True ($doc.saves -eq 0 -and $doc.modified) 'Записана ручная правка'
    }
    'TemporaryTable' {
        # Временная таблица ставит признак изменения на рабочей копии.
        $cache24.created=1
        $doc.modified=$true
        $null=Complete-TableRead24 $app $doc $working $workingHash
        Assert-True ($doc.saves -eq 1 -and !$doc.modified) 'Не завершено чтение таблиц'
    }
    'TabSwitch' {
        # Пользователь переключился на исходную схему до записи.
        $cache24.created=1
        $doc.modified=$true
        $app.ActiveDocument=[pscustomobject]@{PathName=$source}
        Assert-Blocked {Complete-TableRead24 $app $doc $working $workingHash} 'Активная рабочая копия сменилась'
        Assert-True ($doc.saves -eq 0 -and $doc.modified) 'Записана неактивная схема'
    }
    'SavedDuringSolve' {
        # При новом Ctrl+S прежняя привязка снимка должна остаться нетронутой.
        $null=Save-ViewState24 $app $doc $working $source $visible $sourceHash
        $meta=(Get-FileHash -LiteralPath "$working.live.json").Hash
        [IO.File]::WriteAllText($working,'other')
        Assert-Blocked {
            Save-ViewState24 $app $doc $working $source $visible $sourceHash -ExpectedDigest $workingHash
        } 'после создания снимка'
        Assert-True ((Get-FileHash -LiteralPath "$working.live.json").Hash -eq $meta) 'Заменена привязка снимка'
    }
    'FailedRefresh' {
        # Обновление координат не удалось. Повторный запрос тоже не должен вернуть кеш.
        function Invoke-LiraTable {throw 'Нет таблицы'}
        $cache24.tables.nodes=@(@(1,0,0,0),@(2,4,0,0))
        $Refresh=$true
        $read=Get-LiraSnapshot $doc @(2) $true
        Assert-True ($null -eq $read.nodes -and $notes[0] -match 'Таблица 2 недоступна') 'Ошибка обновления скрыта'
        $Refresh=$false
        Assert-Blocked {Get-LiraSnapshot $doc @(2)} 'Нет таблицы'
    }
    'HingeOnPlate' {
        # Один патч меняет тип КЭ 10 на КЭ 11 и добавляет ему шарнир.
        $cache24.tables.nodes=@(@(1,0,0,0),@(2,4,0,0),@(3,0,4,0),@(4,4,4,0))
        $cache24.tables.elements=,@(1,10,'1,2')
        $cache24.tables.assignments=,@(1,1)
        $cache24.tables.restraints=@()
        $patch='{"elements":[[1,11,"1,2,3,4"]],"hinges":[[1,["MY"],[]]]}'|ConvertFrom-Json -AsHashtable
        Assert-Blocked {Get-LiraEdit24 $doc $patch} 'hinges.*отсутствует КЭ 10 с номером 1'
    }
    'DuringImport' {
        # После экспорта меняются данные на диске либо только в памяти ЛИРЫ.
        if(!$Edit){throw 'Нужен способ ручной правки'}
        foreach($table in 'nodes','elements','assignments','restraints','stiffnesses','cases','table14','table15','table17','table22','table28'){
            $cache24.tables[$table]=@()
        }
        function Export-LiraDraft { }
        function New-ViewFile24 {Join-Path $Scratch 'new.lir'}
        function Test-LiraTarget { }
        function Invoke-LoadPlan {
            if($Edit -eq 'Saved'){[IO.File]::WriteAllText($working,'manual')}else{$doc.modified=$true}
            return @{mode='replace';rsn=@()}
        }
        $validated=@{rsn=1}
        Assert-Blocked {
            Invoke-LoadRevision $app $doc 'plan.json' 'result.lir' $Scratch 2 -KeepOpen
        } 'Вкладка изменилась'
        Assert-True ($doc.saves -eq 0 -and $app.imports -eq 0) 'Выполнена запись либо импорт устаревшей версии'
        if($Edit -eq 'Saved'){
            Assert-True ([IO.File]::ReadAllText($working) -eq 'manual') 'Потеряны изменения с диска'
        }else{
            Assert-True $doc.modified 'Сброшен признак несохранённых правок'
        }
    }
    'UnsavedSync' {
        # Обычный sync не должен сохранять несогласованные изменения.
        function Get-ViewRecord24 {return @{file=$working;source=$source}}
        $IncludeUnsaved=$false
        $doc.modified=$true
        Assert-Blocked {Invoke-Sync24 $app $visible $working @{} @{}} 'несохранённые изменения.*-IncludeUnsaved'
        Assert-True ($doc.saves -eq 0 -and $doc.modified) 'Правка записана без явного подхвата'
    }
    'Series' {
        # В серии из двух вариантов проверяем прекращение работ и привязку итоговой версии.
        if(!$Status){throw 'Нужен статус расчёта'}
        function Invoke-PreparedStudy($Job) {
            $session=[ordered]@{process=1;window=10}
            Set-LiveSession24 $session $working "$Job.lir" $cache24
            if($Status -eq 'ok'){$session.result="$Job-result.lir"}
            return @{session=$session;status=$Status}
        }
        $reply=Invoke-PreparedStudies @('A','B') $Scratch 2 $false Live
        Assert-True ($reply.status -eq $Status -and $reply.session.active -eq $working -and
            $reply.items[0].session.tablesCreated -eq 0) 'Потеряны сведения о сеансе'
        if($Status -eq 'ok'){
            Assert-True ($reply.count -eq 2 -and $reply.session.source -eq 'B.lir' -and
                $reply.session.result -eq 'B-result.lir') 'Потеряна привязка последнего варианта'
        }else{
            Assert-True ($reply.count -eq 1 -and $reply.session.source -eq 'A.lir' -and
                !$reply.session.Contains('result')) 'Сбой первого варианта не остановил серию'
        }
    }
    default {throw "Неизвестный сценарий $Scenario"}
}
Assert-True ((Get-FileHash -LiteralPath $source).Hash -eq $sourceHash) 'Изменён исходный файл'
