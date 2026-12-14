#requires -Version 7.2
[CmdletBinding()]
param(
    [Parameter(Position=0,Mandatory)][ValidateSet('status','inspect','create','edit','solve','validate','loads','read-loads','validate-loads','open','focus','sync')][string]$Action,
    [string]$Path, [string]$Spec, [string]$OutFile, [string]$ResultsDir,
    [string]$Scratch = 'work', [int[]]$TableIds = @(2,3,4,9,10,25),
    [ValidateRange(1,2147483647)][int]$TimeoutSec=120,
    [AllowEmptyCollection()][ValidateSet('rsu','rsn')][string[]]$Combinations=@(),
    [switch]$Snapshot, [switch]$Archive, [switch]$Report, [switch]$Reactions,
    [ValidateSet('Live','Quiet','Shared')][string]$UiMode='Live',
    [switch]$NewView, [switch]$ClearSelection, [switch]$Refresh,
    [ValidateRange(1,2147483647)][int]$LoadCase,
    [ValidateRange(1,2147483647)][int[]]$SelectNodes,
    [ValidateRange(1,2147483647)][int[]]$SelectElements,
    [ValidateSet('tf','kN')][string]$ExportUnits='tf',
    [switch]$Patch, [switch]$IncludeUnsaved
)
$ErrorActionPreference='Stop'
Set-StrictMode -Version 3
. "$PSScriptRoot\tables.ps1"
. "$PSScriptRoot\analysis.ps1"
. "$PSScriptRoot\loads.ps1"
. "$PSScriptRoot\results.ps1"
. "$PSScriptRoot\quiet.ps1"
. "$PSScriptRoot\live.ps1"
. "$PSScriptRoot\sync.ps1"
$live=($UiMode -eq 'Live')
$cache24=[ordered]@{tables=[ordered]@{};units='';reused=0;created=0;inputs=$null}
if($Action -eq 'sync'){
    foreach($p in $PSBoundParameters.Keys){
        if($p -notin 'Action','Path','OutFile','ResultsDir','TimeoutSec','UiMode','IncludeUnsaved','Verbose','ErrorAction'){throw "Для sync не используется -$p."}
    }
    if(!$live){throw 'Подхват изменений доступен только в Live.'}
    $null=Get-Command python -CommandType Application
}elseif($IncludeUnsaved){throw 'Параметр -IncludeUnsaved доступен только при sync.'}
if($Refresh -and (!$live -or $Action -ne 'inspect')){throw 'Параметр -Refresh доступен для inspect в Live.'}
if(!$live -and ($NewView -or $Action -in 'open','focus')){throw 'Открытие рабочей вкладки, выделение и -NewView доступны в режиме Live.'}
if($Action -eq 'focus' -and (!$LoadCase -and !$SelectNodes -and !$SelectElements -and !$ClearSelection)){throw 'Выберите загружение или объекты для показа.'}
if($Action -ne 'focus' -and ($LoadCase -or $SelectNodes -or $SelectElements -or $ClearSelection)){throw 'Параметры показа используются вместе с focus.'}
if($Action -eq 'focus' -and $NewView){throw 'Для показа нужна уже открытая рабочая копия.'}
if($Action -in 'open','focus' -and $OutFile){throw 'Для открытия и показа укажите только -Path.'}

function Get-AbsoluteFile([string]$Name) {
    $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($Name)
}
function Open-LiraCopy([string]$Name) {
    $msg=''
    $d=$app.OpenDocument($Name,$false,$true,[ref]$msg)
    if ($msg) { $notes.Add($msg) }
    if ($null -eq $d -or $d.PathName -ne $Name) { throw "Не удалось открыть рабочую копию $Name. $msg" }
    return $d
}
$notes=[Collections.Generic.List[string]]::new()
$creating=$Action -eq 'create'
$specPath=''
if(($Snapshot -or $Archive -or $Report -or $Reactions) -and $Action -ne 'solve'){throw 'Опции выгрузки доступны только для solve.'}
if($Action -eq 'solve' -and ($Snapshot -or $Reactions -or $Report -or $Spec)){
    $null=Get-Command python -CommandType Application -ErrorAction Stop
}
if ($Action -eq 'solve' -and $Spec) {
    $specPath=(Get-Item -LiteralPath $Spec).FullName
    $validated=Invoke-LoadPlan @('validate',$specPath)
    $requested=@()
    if ($validated.rsu) {$requested+='rsu'}
    if ($validated.rsn) {$requested+='rsn'}
    if ($Combinations.Count -and (Compare-Object -ReferenceObject $requested -DifferenceObject $Combinations)) {throw 'Список сочетаний не соответствует плану проверки.'}
    $Combinations=$requested
}
if ($Combinations.Count -and $Action -ne 'solve') { throw 'Параметр -Combinations используется при solve.' }
if ($Action -in 'loads','validate-loads') {
    if (!$Spec) {throw 'Передайте -Spec с планом загружений.'}
    $specPath=(Get-Item -LiteralPath $Spec).FullName
    $validated=Invoke-LoadPlan @('validate',$specPath)
    if ($Action -eq 'validate-loads') { $validated | ConvertTo-Json -Compress; return }
}
if ($Patch -and $Action -ne 'validate') { throw 'Параметр -Patch предназначен для validate.' }
if ($Action -in 'create','edit','validate') {
    if (!$Spec) { throw 'Требуется -Spec с путём к JSON.' }
    $plan=Read-LiraSpec $Spec ($creating -or ($Action -eq 'validate' -and !$Patch))
    if ($Action -eq 'validate') {
        [ordered]@{status='valid'; mode=if($Patch){'edit'}else{'create'}; fields=@($plan.Keys)} | ConvertTo-Json -Compress
        return
    }
}
if ($Action -in 'inspect','edit','solve','loads','read-loads','open','focus','sync') {
    if (!$Path) { throw 'Требуется -Path к сохранённой модели .lir.' }
    $source=(Get-Item -LiteralPath $Path -ErrorAction Stop).FullName
    if ([IO.Path]::GetExtension($source) -ine '.lir') { throw 'Нужен файл .lir.' }
}
if($Action -eq 'read-loads'){
    if($OutFile){
        $exportPath=Get-AbsoluteFile $OutFile
        if([IO.Path]::GetExtension($exportPath) -ine '.json' -or (Test-Path -LiteralPath $exportPath)){throw 'Нужен новый выходной файл .json для плана.'}
    }
    if($ResultsDir -and (Test-Path -LiteralPath $ResultsDir)){throw 'Для сырой выгрузки укажите отдельный новый каталог.'}
}
if ($Action -in 'create','edit','solve','loads') {
    if (!$OutFile) { throw 'Требуется -OutFile с уникальным именем .lir.' }
    $target=Get-AbsoluteFile $OutFile
    $title=[IO.Path]::GetFileNameWithoutExtension($target)
    if ($Action -eq 'solve') {
        if($Archive -and $title -notmatch '^[a-zA-Z0-9_-]+$') { throw 'Для архива используйте латинские буквы, цифры, дефис или подчёркивание.' }
        if (!$ResultsDir) { throw 'Укажите отдельную пустую папку -ResultsDir.' }
        $results=Get-AbsoluteFile $ResultsDir
        if ($results.TrimEnd('\') -eq [IO.Path]::GetDirectoryName($target).TrimEnd('\') -or
            ((Test-Path -LiteralPath $results) -and (![IO.Directory]::Exists($results) -or (Get-ChildItem -LiteralPath $results -Force | Select-Object -First 1)))) {
            throw 'Папка результатов должна быть пустой и отдельной от папки выходного .lir.'
        }
    }
}
if ($Action -eq 'inspect' -and (!$TableIds.Count -or @($TableIds | Where-Object {$_ -lt 2 -or $_ -gt 32}).Count)) { throw 'Допустимы номера таблиц 2–32.' }
$session24=Get-Session24
$prog=$session24.progId
$dirs=Get-ItemProperty -LiteralPath 'HKCU:\Software\LIRA SAPR\LIRA SAPR 2024\Directories'
if ($Action -in 'create','edit','solve','loads') { Test-LiraTarget $target }
if($UiMode -eq 'Quiet'){
    if($Action -eq 'status'){
        $session24 | ConvertTo-Json -Depth 8
        return
    }
    Invoke-Job24 'lira' $PSBoundParameters $TimeoutSec
    return
}
if($live){
    $session24.mode='Live'
    if($session24.running){
        try{$visible=Get-ViewProcess24}catch{
            if($Action -ne 'status'){throw}
            $session24.visible=$false
            $session24 | ConvertTo-Json -Depth 8
            return
        }
    }else{
        if($Action -eq 'status'){
            $session24.visible=$false
            $session24.documents=@()
            $session24 | ConvertTo-Json -Depth 8
            return
        }
        if($Action -in 'focus','sync'){throw 'Нет видимого сеанса. Сначала откройте рабочую копию.'}
    }
}
$mutex=[Threading.Mutex]::new($false,'Local\CodexLiraSapr2024Com')
$held=$false
$doc=$null
$ownPath=$null
$running=$false
$prior=$null
try {
    try { $held=$mutex.WaitOne(0) } catch [Threading.AbandonedMutexException] { $held=$true }
    if (!$held) { throw 'Идёт другая операция навыка ЛИРА-САПР 2024.' }
    if ((Get-Variable -Name 'Lira24PrivateApp' -Scope Global -ErrorAction SilentlyContinue) -and $global:Lira24PrivateApp) {
        $app=$global:Lira24PrivateApp
    } else {
        $app=New-Object -ComObject $prog
    }
    if($live){$visible=Get-ViewProcess24}
    $units=$app.MeasurementUnits
    $unitData=[ordered]@{geometry=$units.Geometry; sections=$units.Sections; displacements=$units.Displacements; force=$units.Forces1; forceLength=$units.Forces2; loads=$units.Loads1}
    $docs=@(for ($i=0; $i -lt $app.DocumentCount; $i++) {
        $d=$app.Document($i)
        $info=[ordered]@{title=$d.Title; path=$d.PathName; modified=$d.IsModified()}
        if($live){
            $record=Get-ViewRecord24 $d.PathName $visible
            $info.workingCopy=($null -ne $record)
            $info.active=($d.PathName -eq $app.ActiveDocument.PathName)
            if($info.workingCopy){
                $info.source=$record.source
                $info.unchanged=(!$info.modified -and (Get-FileHash -LiteralPath $record.file).Hash -eq $record.sha256)
            }
        }
        $info
    })
    $answer=[ordered]@{action=$Action; version=$session24.version; units=$unitData}
    if ($Action -eq 'status') {
        $answer.mode=$UiMode
        $answer.running=$true
        if($live){$answer.visible=$true; $answer.processes=@($visible.process); $answer.isolatedReady=$false; $answer.window=$visible.window}
        $answer.progId=$prog
        $answer.documents=$docs
        $answer.workDirectory=$dirs.WorkDirectory
        $answer.dataDirectory=$dirs.DataDirectory
        $answer | ConvertTo-Json -Depth 10
        return
    }
    if($Action -eq 'sync'){
        Invoke-Sync24 $app $visible $source $unitData $answer
        $answer | ConvertTo-Json -Depth 20 -Compress
        return
    }
    if ($docs.Count) {
        if(!$live){$prior=$app.ActiveDocument}
        if (!$live -and $Action -in 'loads','read-loads') { throw 'Для текстового обмена нужен свободный сеанс.' }
        if (!$live -and $Action -eq 'solve') { throw 'Расчёт копии запускайте в свободном сеансе. Открытые документы оставлены без изменений.' }
        foreach ($d in $docs) {
            if (!$creating -and $d.path -eq $source -and $d.modified) {
                if($live -and $d.workingCopy -and $d.active){throw 'Вкладка изменена вручную. Для явного подхвата текущих правок есть sync -IncludeUnsaved.'}
                throw 'У открытого исходника есть несохранённые изменения. Копия с диска их не отражает.'
            }
            if ($Action -in 'create','edit','loads','solve' -and $d.title -eq $title) { throw 'Документ с таким именем уже открыт.' }
        }
    }
    if ($Action -in 'create','edit','solve','loads') {
        Test-LiraTarget $target
        $null=[IO.Directory]::CreateDirectory([IO.Path]::GetDirectoryName($target))
    }
    if($live){
        $cache24.units=$unitData|ConvertTo-Json -Compress
        if($creating){$source='';$sourceHash=''}else{$sourceHash=(Get-FileHash -LiteralPath $source).Hash}
        $current=Get-CurrentView24 $app $visible $source $sourceHash $NewView $creating ($Action -in 'open','focus')
        if($Action -eq 'focus' -and !$current){throw 'Для показа нужна активная рабочая копия.'}
        $reused=($null -ne $current)
        $tmp=Get-AbsoluteFile $Scratch
        if($current){
            Restore-ViewTables24 $current
            $working=$current.file
            $workingHash=$current.sha256
            $source=$current.source
            $sourceHash=$current.sourceHash
            if((Get-FileHash -LiteralPath $source).Hash -ne $sourceHash){throw 'Сохранённая версия изменилась вне этой операции.'}
        }else{
            $hint=if($creating){$title}else{[IO.Path]::GetFileNameWithoutExtension($source)}
            $working=New-ViewFile24 $hint
            $workingHash=''
        }
        $answer.session=[ordered]@{mode='Live';process=$visible.process;window=$visible.window;reused=$reused;isolated=$false;closed=$false}
    }
    if ($creating) {
        $description=if ($plan.Contains('description')) {[string]$plan.description} else {''}
        $loadMode=if ($plan.Contains('loadValues')) {[int]$plan.loadValues} else {0}
        $newTitle=if($live){[IO.Path]::GetFileNameWithoutExtension($working)}else{$title}
        $doc=$app.CreateNewDocument($newTitle,[int]$plan.systemLabel,$description,$loadMode)
        if ($null -eq $doc -or $doc.Title -ne $newTitle) { throw 'Не удалось создать схему с заданным именем.' }
        $ownPath=$doc.PathName
    } elseif ($live) {
        if($reused){
            $doc=$app.ActiveDocument
            Confirm-View24 $app $doc $working
            if($doc.IsModified()){throw 'Обнаружены несохранённые изменения.'}
        } else {
            [IO.File]::Copy($source,$working,$false)
            [IO.File]::SetAttributes($working,[IO.FileAttributes]::Normal)
            $workingHash=(Get-FileHash -LiteralPath $working).Hash
            if ($workingHash -ne $sourceHash){throw 'Содержимое копии изменилось во время чтения.'}
            $doc=Open-LiraCopy $working
            if($doc.IsModified()){throw 'ЛИРА открыла копию с изменениями. Проверьте сообщения перед продолжением.'}
            $null=Save-ViewState24 $app $doc $working $source $visible $sourceHash
        }
        $ownPath=$working
        $answer.source=$source
    } else {
        $sourceHash=(Get-FileHash -LiteralPath $source).Hash
        if ($Action -eq 'solve') { $copy=$target }
        else {
            $tmp=Get-AbsoluteFile $Scratch
            $null=[IO.Directory]::CreateDirectory($tmp)
            $copy=Join-Path $tmp ('Read24_'+[guid]::NewGuid().ToString('N').Substring(0,12)+'.lir')
            Test-LiraTarget $copy
        }
        [IO.File]::Copy($source,$copy,$false)
        [IO.File]::SetAttributes($copy,[IO.FileAttributes]::Normal)
        if ((Get-FileHash -LiteralPath $copy).Hash -ne $sourceHash) { throw 'Содержимое копии изменилось во время чтения.' }
        $doc=Open-LiraCopy $copy
        $ownPath=$copy
        $answer.source=$source
    }
    if ($doc.PathName -ne $app.ActiveDocument.PathName) { throw 'Активный документ сменился.' }
    $answer.systemLabel=$doc.SystemLabel
    if ($Action -in 'open','focus'){
        if($Action -eq 'focus'){
            if($LoadCase){
                $cases=(Get-LiraSnapshot $doc @(25)).cases
                $workingHash=Complete-TableRead24 $app $doc $working $workingHash
                $null=Save-ViewState24 $app $doc $working $source $visible $sourceHash -ExpectedDigest $workingHash
                if($LoadCase -notin @($cases | ForEach-Object {[int]$_[0]})){throw "Нет загружения $LoadCase."}
            }
            Set-LiraFocus24 $app $doc $working $LoadCase $SelectNodes $SelectElements $ClearSelection
        }
        $answer.loadCase=$doc.CurrentLoadCase
        $answer.status=if($notes.Count){'review'}else{'ok'}
    } elseif ($Action -eq 'inspect') {
        $answer.tables=Get-LiraSnapshot $doc $TableIds $true
        $answer.status=if ($notes.Count) {'review'} else {'ok'}
    } elseif ($Action -in 'loads','read-loads') {
        if ($Action -eq 'loads' -and $units.Geometry -ne 0) { throw 'Проверьте единицы геометрии. Для привязки нагрузок нужны метры.' }
        if ($Action -eq 'loads') {
            $answer.loads=Invoke-LoadRevision $app $doc $specPath $target $tmp $TimeoutSec -KeepOpen:$live
            if($live){
                $doc=$app.ActiveDocument
                $working=$answer.loads.working
                try{$cache24.inputs=Invoke-LoadPlan @('read',$answer.loads.roundtrip)}
                catch{$cache24.inputs=$null; $notes.Add("Нет снимка нагрузок для сравнения. $($_.Exception.Message)")}
                $workingHash=$answer.loads.liveDigest
                $answer.session.documentChanged=$true
            }
            $answer.file=$target
        } else {
            $answer.loads=Invoke-LoadRevision $app $doc '' '' $tmp $TimeoutSec -KeepOpen:$live
            if($live){
                $workingHash=$answer.loads.liveDigest
                $answer.loads.Remove('liveDigest')
                $cache24.inputs=$answer.loads
            }
            $answer.loads.sha256=$sourceHash
            if ($OutFile -or $ResultsDir){
                $where=[IO.Path]::GetDirectoryName($answer.loads.textFile)
                $state=Get-Content -LiteralPath (Join-Path $where 'model.json') -Raw | ConvertFrom-Json -AsHashtable
                $state.systemLabel=$state.system
                $state.loadValues=$state.mode
                $state.sha256=$sourceHash
                $state.rsn=$answer.loads.rsn
                $state.units=$unitData
                $state.version=$session24.version
                $state.title=[IO.Path]::GetFileNameWithoutExtension($source)
                $rawCopy=$answer.loads.Clone()
                $rawCopy.Remove('textFile')
                Save-LiraJson $rawCopy (Join-Path $where 'readback.json')
                [IO.File]::WriteAllText((Join-Path $where 'model.json'),(ConvertTo-Json -InputObject $state -Depth 30))
                if ($ResultsDir){
                    $dst=Get-AbsoluteFile $ResultsDir
                    if(Test-Path -LiteralPath $dst){throw 'Каталог выгрузки уже существует.'}
                    $null=[IO.Directory]::CreateDirectory($dst)
                    foreach($item in 'model.json','readback.json','source.txt') {
                        [IO.File]::Copy((Join-Path $where $item),(Join-Path $dst $item),$false)
                    }
                    $answer.results=$dst
                }
                if ($OutFile){
                    $line=& python -B -X utf8 "$PSScriptRoot\export_plan.py" $where $exportPath --units $ExportUnits
                    $ecode=$LASTEXITCODE
                    $ex=$line | ConvertFrom-Json -AsHashtable
                    if($ecode -or $ex.status -ne 'ok'){throw "Не удалось экспортировать редактируемый план. $($ex.error)"}
                    $answer.export=$ex
                }
            }
        }
        $answer.status=if ($notes.Count) {'review'} else {'ok'}
    } elseif ($Action -eq 'solve') {
        $snap=$null
        if($Spec -or $Snapshot -or $Reactions -or $Report) {
            $snap=Get-ResultSnapshot $doc $unitData $title $session24.version
        }
        if($live -and !$cache24.created){Confirm-CleanView24 $app $doc $working $workingHash}
        $running=$true
        $run=Invoke-LiraAnalysis -App $app -Document $doc -Path $target -ResultsDir $results -TimeoutSec $TimeoutSec -Combinations $Combinations -KeepOpen:$live
        if($live){$workingHash=$run.liveDigest}
        $running=$run.status -in 'timeout','stopped'
        if ($run.status -eq 'ok') {
            Complete-LiraAnalysis $app $snap $run $answer $results $target $specPath $Report $Reactions $Archive $TimeoutSec
        }
        if($live -and $answer.Contains('archive')){
            $answer.archive.note='В 2024 R2.3 упаковка может добавить сообщение TemplatesPaneView.cpp в окно ЛИРЫ. Проверены оглавление и контрольные суммы модели, протокола и полных CSV.'
        }
        $answer.analysis=$run
        $answer.status=$run.status
        $answer.file=$target
        if (!$running -and $app.DocumentCount -eq 0) { $doc=$null }
    } else {
        if ($units.Geometry -ne 0) { throw 'Работа с координатами рассчитана на геометрию в метрах. Настройки программы не менялись.' }
        $checks=[ordered]@{}
        if($creating){
            $barData=Convert-BarOptions $plan ([int]$doc.SystemLabel) $plan.elements
        }else{
            $edit=Get-LiraEdit24 $doc $plan
            $checks=$edit.existing
            if($live -and !$cache24.created){Confirm-CleanView24 $app $doc $working $workingHash}
        }
        foreach ($key in 'nodes','elements','stiffnesses','assignments','restraints','angles','hinges','designSections') {
            if (!$plan.Contains($key)) { continue }
            if ($app.ActiveDocument.PathName -ne $ownPath) { throw 'Активный документ сменился.' }
            $kind=Get-LiraTableId $key
            if($creating){
                if($barData.Contains($key)) { $rows=$barData[$key] } else { $rows=$plan[$key] }
                if ($key -in 'assignments','restraints' -or $barData.Contains($key)) {
                    $base=Invoke-LiraTable $doc $kind
                    $rows=Merge-LiraRows $base $rows $key
                }
            }else{
                $rows=$edit.pending[$key]
            }
            $got=Invoke-LiraTable $doc $kind $rows
            Assert-LiraRows $rows $got $key
            $checks[$key]=$got
        }
        if ($creating -and $plan.Contains('selfWeight')) {
            # Пустой BSTR иногда выдаётся как нулевой указатель. InvokeMember корректно читает оба варианта.
            $reply=$doc.GetType().InvokeMember('SetDeadWeightLoad',[Reflection.BindingFlags]::InvokeMethod,$null,$doc,([object[]]@([int]32,[single]$plan.selfWeight)))
            if ($reply) { $notes.Add([string]$reply) }
        }
        if ((Test-Path -LiteralPath $target) -or $app.ActiveDocument.PathName -ne $ownPath) { throw 'Перед сохранением сменился документ или возник конфликт пути.' }
        if($live){
            $cache24.inputs=$null
            # Apply уже вызвал RefillFromModel и сверку каждой записанной таблицы.
            # При обычном переносе узлов не пересоздаём неизменённые таблицы.
            if(!$creating -and $plan.Count -eq 1 -and $plan.Contains('nodes')){
                $cache24.tables.nodes=$checks.nodes
            }else{
                $cache24.tables=[ordered]@{}
                foreach($key in $checks.Keys){
                    $kind=Get-LiraTableId $key
                    $got=Invoke-LiraTable $doc $kind
                    Assert-LiraRows $checks[$key] $got $key
                    $alias=if($LiraBarKinds.Contains($key)){"table$kind"}else{$key}
                    $cache24.tables[$alias]=$got
                }
            }
            if($creating){
                if([IO.File]::Exists($working) -or $app.ActiveDocument.PathName -ne $ownPath){throw 'Сменился документ или занят путь.'}
                $doc.SaveAs($working,$false)
                Confirm-View24 $app $doc $working
                if($doc.IsModified()){throw 'Не подтверждено сохранение новой схемы.'}
            }else{
                Save-WorkingView24 $app $doc $working $workingHash
                if ((Get-FileHash -LiteralPath $source).Hash -ne $sourceHash) {throw 'Исходник изменился во время работы.'}
            }
            $workingHash=(Get-FileHash -LiteralPath $working).Hash
            Test-LiraTarget $target
            [IO.File]::Copy($working,$target,$false)
            if((Get-FileHash -LiteralPath $target).Hash -ne $workingHash){throw 'Контрольные суммы рабочей и сохранённой версии отличаются.'}
            $answer.checkedBy='liveTablesAndFileHash'
        }else{
        # Сначала проверяем сохранённую схему в рабочем каталоге на том же диске.
        # Имя внутри ЛИРЫ при этом совпадает с запрошенным. Непроверенный файл не выдаём как готовый.
        $draftFolder=Join-Path ([IO.Path]::GetDirectoryName($target)) ('Check24_'+[guid]::NewGuid().ToString('N').Substring(0,12))
        if (Test-Path -LiteralPath $draftFolder) { throw 'Конфликт имён временного каталога.' }
        $null=[IO.Directory]::CreateDirectory($draftFolder)
        $draft=Join-Path $draftFolder ([IO.Path]::GetFileName($target))
        $doc.SaveAs($draft,$false)
        if ($doc.PathName -ne $draft -or $doc.IsModified() -or ![IO.File]::Exists($draft)) { throw 'Не подтверждено сохранение новой схемы.' }
        $ownPath=$draft
        $doc.Close()
        $doc=$null
        $savedHash=(Get-FileHash -LiteralPath $draft).Hash
        $doc=Open-LiraCopy $draft
        if ($doc.SystemLabel -ne $answer.systemLabel) { throw 'Изменился признак схемы.' }
        foreach ($key in $checks.Keys) {
            $got=Invoke-LiraTable $doc (Get-LiraTableId $key)
            Assert-LiraRows $checks[$key] $got $key
        }
        if($doc.PathName -ne $ownPath -or $app.ActiveDocument.PathName -ne $ownPath){throw 'Перед публикацией активная схема сменилась.'}
        $doc.Close()
        $doc=$null
        if ((Get-FileHash -LiteralPath $draft).Hash -ne $savedHash) { throw 'Схема изменилась во время повторного чтения.' }
        if (!$creating -and (Get-FileHash -LiteralPath $source).Hash -ne $sourceHash) { throw 'Исходный файл изменился во время работы.' }
        [IO.File]::Move($draft,$target,$false)
        try{[IO.Directory]::Delete($draftFolder,$false)}catch [IO.IOException]{ $notes.Add("Остались служебные файлы в $draftFolder.") }
        $answer.checkedBy='reopened'
        }
        $answer.verifiedTables=@($checks.Keys)
        $answer.nodeCount=$checks.nodes.Count
        $answer.elementCount=$checks.elements.Count
        $answer.file=$target
        $answer.status=if ($notes.Count) {'review'} else {'ok'}
    }
    if (!$creating -and (Get-FileHash -LiteralPath $source).Hash -ne $sourceHash) { throw 'Исходный файл изменился во время работы.' }
    if($live) {
        $aliasPath=if($Action -in 'create','edit','loads'){$target}else{$source}
        Set-LiveSession24 $answer.session $working $aliasPath $cache24
        if(!$running){
            if($Action -eq 'inspect'){$workingHash=Complete-TableRead24 $app $doc $working $workingHash}
            $aliasHash=if($Action -in 'create','edit','loads'){$workingHash}else{$sourceHash}
            $resultFile=if($Action -eq 'solve' -and $run.status -eq 'ok'){$target}else{''}
            $refreshed=Save-ViewState24 $app $doc $working $aliasPath $visible $aliasHash $resultFile $workingHash
            if($refreshed.Contains('result')){$answer.session.result=$refreshed.result}
            $answer.session.documentCount=$app.DocumentCount
        }
    }
    $answer.messages=$notes.ToArray()
    $answer | ConvertTo-Json -Depth 14 -Compress
} catch {
    if($_.Exception.Message -match '0x800706BE|0x80010108|0x800706BA'){
        throw "Связь с ЛИРОЙ оборвалась. Проверьте status и уже записанные версии. Повторный запуск автоматически не выполняется. $($_.Exception.Message)"
    }
    throw
} finally {
    try {
        if (!$live -and !$running -and $null -ne $doc -and $ownPath -and $doc.PathName -eq $ownPath) { $doc.Close() }
        if (!$running -and $null -ne $prior) { $prior.Activate() }
    } finally {
        if ($held) { $mutex.ReleaseMutex() }
        $mutex.Dispose()
    }
}
