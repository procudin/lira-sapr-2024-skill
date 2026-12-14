#requires -Version 7.2
# Только объекты в памяти и файлы во временной папке, без регистрации COM.
param([Parameter(Mandatory)][string]$Scratch)
$ErrorActionPreference='Stop'
Set-StrictMode -Version 3
$scripts=Join-Path (Split-Path $PSScriptRoot) 'scripts'
foreach($name in 'tables','live','results','loads','study-run'){. "$scripts\$name.ps1"}
function Assert-True([bool]$Ok,[string]$Reason){if(!$Ok){throw $Reason}}
function Assert-Blocked([scriptblock]$Run,[string]$Expected) {
    try{& $Run | Out-Null}
    catch{if($_.Exception.Message -notmatch $Expected){throw}; return}
    throw "Не сработала защита. Ожидалось $Expected."
}

$live=$true
$Refresh=$false
$notes=[Collections.Generic.List[string]]::new()
$working=Join-Path $Scratch 'working.lir'
$source=Join-Path $Scratch 'original.lir'
foreach($f in $working,$source){[IO.File]::WriteAllText($f,'original')}
$workingHash=$sourceHash=(Get-FileHash -LiteralPath $working).Hash
$visible=@{process=1;start='42';window=10}
$doc=[pscustomobject]@{PathName=$working;modified=$false;saves=0;SystemLabel=2;Description='';LoadsValsType=0}
$doc|Add-Member -MemberType ScriptMethod -Name IsModified -Value {return $this.modified}
$doc|Add-Member -MemberType ScriptMethod -Name Save -Value {$this.saves++; $this.modified=$false}
$app=[pscustomobject]@{DocumentCount=1;ActiveDocument=$doc;imports=0}
$app|Add-Member -MemberType ScriptMethod -Name ImportFile -Value {$this.imports++;throw 'Unexpected import'}
$cache24=@{created=0;reused=0;units='{}';inputs=$null;tables=[ordered]@{}}

# Не принимаем ручную правку автоматически, даже если просмотр прочитал весь кеш.
$doc.modified=$true
Assert-Blocked {Complete-TableRead24 $app $doc $working $workingHash} 'Вкладка изменилась'
Assert-True ($doc.saves -eq 0 -and $doc.modified) 'Записана ручная правка'
$doc.modified=$false
$cache24.created=1
$doc.modified=$true
$null=Complete-TableRead24 $app $doc $working $workingHash
Assert-True ($doc.saves -eq 1 -and !$doc.modified) 'Не завершено чтение таблиц'
$cache24.created=0

# Нажатие Ctrl+S во время расчёта не должно связать прежний расчёт с новой моделью.
[IO.File]::WriteAllText($working,'other')
Assert-Blocked {Save-ViewState24 $app $doc $working $source $visible $sourceHash -ExpectedDigest $workingHash} 'после создания снимка'
Assert-True (![IO.File]::Exists("$working.live.json")) 'Появилась ошибочная привязка'
[IO.File]::WriteAllText($working,'original')

# Принудительное перечитывание не должно вернуть старые координаты после ошибки.
function Invoke-LiraTable {throw 'Нет таблицы'}
$cache24.tables.nodes=@(@(1,0,0,0),@(2,4,0,0))
$Refresh=$true
$null=Get-LiraSnapshot $doc @(2) $true
$Refresh=$false
Assert-Blocked {Get-LiraSnapshot $doc @(2)} 'Нет таблицы'

# Сначала проверять типы КЭ с учётом всех строк патча.
$cache24.tables.nodes=@(@(1,0,0,0),@(2,4,0,0),@(3,0,4,0),@(4,4,4,0))
$cache24.tables.elements=,@(1,10,'1,2')
$cache24.tables.assignments=,@(1,1)
$cache24.tables.restraints=@()
$patch='{"elements":[[1,11,"1,2,3,4"]],"hinges":[[1,["MY"],[]]]}'|ConvertFrom-Json -AsHashtable
Assert-Blocked {Get-LiraEdit24 $doc $patch} 'КЭ 10'

# Между экспортом и импортом пользователь изменил исходную вкладку.
foreach($table in 'stiffnesses','cases','table14','table15','table17','table22','table28'){
    $cache24.tables[$table]=@()
}
function Export-LiraDraft { }
function New-ViewFile24 {Join-Path $Scratch 'new.lir'}
function Test-LiraTarget { }
function Invoke-LoadPlan {
    if($manualSave){[IO.File]::WriteAllText($working,'manual')}else{$doc.modified=$true}
    return @{mode='replace';rsn=@()}
}
$validated=@{rsn=1}
foreach($manualSave in $false,$true){
    $doc.modified=$false
    Assert-Blocked {
        Invoke-LoadRevision $app $doc 'plan.json' 'result.lir' $Scratch 2 -KeepOpen
    } 'Вкладка изменилась'
    Assert-True ($doc.saves -eq 1 -and !$app.imports) 'Выполнена запись либо импорт устаревшей версии'
}

# Остановка первого расчёта в серии должна вернуть статус, а не исключение или повтор.
function Invoke-PreparedStudy {
    $session=[ordered]@{process=1;window=10}
    Set-LiveSession24 $session $working $source $cache24
    return @{session=$session;status=$halt}
}
foreach($halt in 'timeout','stopped','ok'){
    $dir=Join-Path $Scratch $halt
    $null=[IO.Directory]::CreateDirectory($dir)
    $reply=Invoke-PreparedStudies @('A','B') $dir 2 $false Live
    Assert-True ($reply.status -eq $halt -and $reply.session.source -eq $source -and
        $reply.session.active -eq $working -and $reply.items[0].session.tablesCreated -eq 0) 'Потеряны поля серии'
    $expected=if($halt -eq 'ok'){2}else{1}
    Assert-True ($reply.count -eq $expected) 'Лишняя попытка расчёта'
}
'Live OK'
