# Интерфейс для статических нагрузок и сочетаний ЛИРА-САПР 2024 R2.3.
function Invoke-LoadPlan {
    param([string[]]$Arguments)
    $output = & python -X utf8 "$PSScriptRoot\loadplan.py" @Arguments
    $exitCode = $LASTEXITCODE
    if (!$output) { throw 'Для задания нагрузок необходим Python 3.10+.' }
    $value = $output | ConvertFrom-Json -AsHashtable -Depth 40
    if ($exitCode -or $value.Contains('error')) { throw "Ошибка данных нагрузок. $($value.error)" }
    return $value
}

function Export-LiraDraft($App24,$Document,[string]$Destination,[int]$Seconds) {
    $fileName = $Document.Title
    if ($fileName -notmatch '^(Read24_|Test24_|LV_[\p{L}0-9_-]{1,13}_)[a-f0-9]{12}$' -or $Document.PathName -ne $App24.ActiveDocument.PathName) {
        throw 'Для экспорта нужна активная временная копия.'
    }
    $folder=$dirs.TextDataDirectory
    if (![IO.Directory]::Exists($folder)) { throw 'Проверьте каталог текстовых данных ЛИРЫ.' }
    $file=Join-Path $folder "$fileName.txt"
    if (Get-ChildItem -LiteralPath $folder -Filter "$fileName.*" -Force | Select-Object -First 1) {throw 'Конфликт имён при экспорте текста.'}
    $App24.StartCmd(5049)
    $watch=[Diagnostics.Stopwatch]::StartNew()
    $previous=-1
    while ($watch.Elapsed.TotalSeconds -lt $Seconds) {
        Start-Sleep -Milliseconds 200
        if (![IO.File]::Exists($file)) { continue }
        $length=(Get-Item -LiteralPath $file).Length
        if ($length -gt 0 -and $length -eq $previous) {
            try { $stream=[IO.File]::Open($file,'Open','Read','None') } catch [IO.IOException] {continue}
            $stream.Dispose()
            if ($App24.ActiveDocument.PathName -ne $Document.PathName) { throw 'После экспорта сменился документ.' }
            [IO.File]::Move($file,$Destination)
            return
        }
        $previous=$length
    }
    throw "Не дождались текста $file. Проверьте окно ЛИРЫ."
}

function Read-DclMatrix($T) {
    [object]$x=$null
    $T.GetContents([ref]$x)
    if ($null -eq $x -or $x.Rank -ne 2 -or $x.GetLength(1) -lt 8) { throw 'Проверьте формат таблицы РСН.' }
    $rows=[Collections.Generic.List[object]]::new()
    for ($i=0;$i -lt $x.GetLength(0);$i++) {
        $row=[object[]]::new($x.GetLength(1))
        for ($j=0;$j -lt $x.GetLength(1);$j++) { $row[$j]=$x[$i,$j] }
        $rows.Add($row)
    }
    return ,$rows.ToArray()
}

function Invoke-LiraDcl($Document,[object[]]$Columns,[int]$CaseCount=0,$PlanMeta=$null) {
    # Первый столбец сочетаний в схеме СП 20 имеет индекс 8 (отсчёт от 0).
    # $null вместо параметров создаёт другую таблицу.
    $pars=[object[]]@('1(ID=1)',7,'',0,0,'1','1','1',0,0,0,1,0)
    $list=$Document.AllTables
    $idx=$list.ItemCount
    $name='Dcl_'+[guid]::NewGuid().ToString('N').Substring(0,8)
    if($live){$cache24.created++}
    $t=$list.CreateNewItem(24,$pars,0,$name,-1)
    if ($null -eq $t) { throw 'Не удалось создать таблицу ввода РСН.' }
    try {
        [object]$settings=$null
        $t.GetParameters([ref]$settings)
        if ($settings[1] -ne 7) { throw 'РСН требуют профиля СП 20.13330.2011/2016.' }
        $rows=Read-DclMatrix $t
        if ($PSBoundParameters.ContainsKey('Columns') -and $Columns.Count) {
            if ($rows.Length -ne $CaseCount+1) { throw 'Число загружений в ЛИРЕ отличается от плана.' }
            $lines=for ($i=0;$i -le $CaseCount;$i++) {
                if ($i -gt 0 -and $PlanMeta -and $PlanMeta.labels.Count) {
                    $rows[$i][2]=$PlanMeta.labels[$i-1]
                    $meta=$PlanMeta.settings[$i-1]
                    $rows[$i][4]=if($meta.Contains('sign') -and $meta.sign){'+/-'}else{'+'}
                    $rows[$i][5]=if($meta.Contains('group')){$meta.group}else{0}
                    $rows[$i][6]=$meta.gamma
                    $rows[$i][7]=$meta.long
                }
                $values=foreach ($v in $rows[$i][0..7]) { ConvertTo-LiraCell $v }
                $extra=foreach($col in $Columns) {
                    if ($i -eq 0) { "$($col.name);;1;" } else { ConvertTo-LiraCell $col.factors[$i-1] }
                }
                (@($values)+@($extra)) -join [char]9
            }
            $t.SetContents(($lines -join "`r`n"))
            $errText=''
            if (!$t.Apply([ref]$errText)) { throw "ЛИРА отклонила РСН. $errText" }
            $t.RefillFromModel()
            $rows=Read-DclMatrix $t
        }
        if ($PlanMeta -and $PlanMeta.labels.Count -and $PlanMeta.rsn.Count) {
            for ($i=1;$i -lt $rows.Length;$i++) {
                $m=$PlanMeta.settings[$i-1]
                $expectedSign=if ($m.Contains('sign') -and $m.sign) {'+/-'} else {'+'}
                $expectedGroup=if ($m.Contains('group')) {$m.group} else {0}
                if ($rows[$i][2] -ne $PlanMeta.labels[$i-1] -or $rows[$i][4] -ne $expectedSign -or [int]$rows[$i][5] -ne $expectedGroup -or
                    [math]::Abs([double]$rows[$i][6]-[double]$m.gamma) -gt 1e-6 -or [math]::Abs([double]$rows[$i][7]-[double]$m.long) -gt 1e-6) {
                    throw "Не подтверждены параметры РСН загружения $i."
                }
            }
        }
        $rsn=[Collections.Generic.List[object]]::new()
        for ($col=8;$col -lt $rows[0].Length;$col++) {
            $head=[string]$rows[0][$col]
            if (!$head) { continue }
            $factors=for ($r=1;$r -lt $rows.Length;$r++) { [double]($rows[$r][$col].ToString().Replace(',','.')) }
            $rsn.Add([ordered]@{name=($head -split ';')[0];factors=@($factors)})
        }
        return ,$rsn.ToArray()
    } finally {
        if ($list.ItemCount -gt $idx -and $list.Item($idx).Name -eq $name) { $list.Delete($idx) }
        else { throw 'Не подтверждена временная таблица РСН.' }
    }
}

function Assert-LiraDcl($Expected,$Actual) {
    if ($Expected.Count -ne $Actual.Count) { throw 'Изменилось количество сочетаний РСН.' }
    for ($i=0;$i -lt $Expected.Count;$i++) {
        $e=$Expected[$i]; $a=$Actual[$i]
        if ($e.name -cne $a.name -or $e.factors.Count -ne $a.factors.Count) { throw "Не подтверждено РСН $($e.name)." }
        for ($j=0;$j -lt $e.factors.Count;$j++) {
            if ([math]::Abs([double]$e.factors[$j]-[double]$a.factors[$j]) -gt 1e-7) {
                throw "Не совпал коэффициент РСН $($e.name), загружение $($j+1)."
            }
        }
    }
}
function Invoke-LoadRevision($App24,$Original,[string]$PlanPath,[string]$TargetPath,[string]$Workspace,[int]$Seconds,[switch]$KeepOpen) {
    $id=[guid]::NewGuid().ToString('N').Substring(0,12)
    $folder=Join-Path $Workspace "loads_$id"
    $null=[IO.Directory]::CreateDirectory($folder)
    $before=Join-Path $folder 'source.txt'
    $snapshot=Join-Path $folder 'model.json'
    $import=Join-Path $folder "Plan24_$id.txt"
    $draft=Join-Path $folder "Test24_$id.lir"
    $after=Join-Path $folder 'roundtrip.txt'
    $desc=$Original.Description
    $tableSet=@(2,3,4,9,10,25)
    if($Original.SystemLabel -in 2,5){$tableSet+=14,15,17,22,28}
    $state=Get-LiraSnapshot $Original $tableSet
    $state.system=$Original.SystemLabel
    $state.mode=$Original.LoadsValsType
    if(!$PlanPath -or !$validated.rsn){$priorRsn=(Get-LiraSnapshot $Original @(24)).rsn}
    if($KeepOpen){
        $oldDigest=Complete-TableRead24 $App24 $Original $working $workingHash
        $null=Save-ViewState24 $App24 $Original $working $source $visible $sourceHash -ExpectedDigest $oldDigest
    }
    Save-LiraJson $state $snapshot
    Export-LiraDraft $App24 $Original $before $Seconds
    if(!$PlanPath){
        $raw=Invoke-LoadPlan @('read',$before)
        if($KeepOpen){
            Confirm-CleanView24 $App24 $Original $working $oldDigest
            $raw.liveDigest=$oldDigest
        }
        $raw.rsn=$priorRsn
        $raw.textFile=$before
        return $raw
    }
    $planned=Invoke-LoadPlan @('build',$PlanPath,$before,$snapshot,$import)
    if($planned.mode -eq 'extend' -and !$planned.rsn.Count -and $priorRsn.Count){
        throw 'Для существующих РСН задайте в плане полную матрицу rsn.'
    }
    if($KeepOpen){$draft=New-ViewFile24 ([IO.Path]::GetFileNameWithoutExtension($TargetPath))}
    $newDoc=$null
    Test-LiraTarget $draft
    try {
        if($KeepOpen){Confirm-CleanView24 $App24 $Original $working $oldDigest}
        $newDoc=$App24.ImportFile($import,'')
        if ($null -eq $newDoc -or $newDoc.Title -ne "Plan24_$id" -or $App24.ActiveDocument.PathName -ne $newDoc.PathName) {
            throw 'ЛИРА не открыла подготовленный текст.'
        }
        if ($newDoc.SystemLabel -ne $state.system -or $newDoc.LoadsValsType -ne $state.mode) { throw 'Изменился признак схемы или тип нагрузок.' }
        if ($desc) { $newDoc.Description=$desc }
        # В текст не попадают все параметры каталога сечений.
        $stiff=Invoke-LiraTable $newDoc 9 $state.stiffnesses
        Assert-LiraRows $state.stiffnesses $stiff 'stiffnesses'
        if ($planned.labels.Count) {
            # Коды документа 8 и обозначения видов в таблицах 24 и 25 различаются.
            $cases=Invoke-LiraTable $newDoc 25
            if ($cases.Count -ne $planned.caseCount) { throw 'Изменилось число загружений.' }
            for ($i=0;$i -lt $cases.Count;$i++) { $cases[$i][3]=$planned.labels[$i] }
            $caseData=Invoke-LiraTable $newDoc 25 $cases
            Assert-LiraRows $cases $caseData 'cases'
        }
        if ($planned.rsn.Count) {
            $stored=Invoke-LiraDcl $newDoc $planned.rsn $planned.caseCount $planned
            Assert-LiraDcl $planned.rsn $stored
        }
        if ($App24.ActiveDocument.PathName -ne $newDoc.PathName) { throw 'Изменилась активная схема.' }
        $newDoc.SaveAs($draft,$false)
        if ($newDoc.IsModified() -or $newDoc.PathName -ne $draft) {throw 'Не удалось сохранить черновик.'}
        if($KeepOpen){$draftHash=(Get-FileHash -LiteralPath $draft).Hash}
        if(!$KeepOpen){
            $newDoc.Close()
            $newDoc=$null
            $newDoc=Open-LiraCopy $draft
        }
        if ($newDoc.SystemLabel -ne $state.system -or $newDoc.LoadsValsType -ne $state.mode) { throw 'Изменились параметры сохранённой модели.' }
        $checks=@('nodes','elements','restraints','stiffnesses','assignments')
        if($Original.SystemLabel -in 2,5){$checks+='table14','table15','table17','table22','table28'}
        $rechecked=[ordered]@{}
        foreach ($key in $checks) {
            $actual=Invoke-LiraTable $newDoc (Get-LiraTableId $key)
            Assert-LiraRows $state[$key] $actual $key
            $rechecked[$key]=$actual
        }
        if ($planned.labels.Count) {
            $finalCases=Invoke-LiraTable $newDoc 25
            Assert-LiraRows $cases $finalCases 'cases'
            $rechecked.cases=$finalCases
        }
        $verified=Invoke-LiraDcl $newDoc -PlanMeta $planned
        Assert-LiraDcl $planned.rsn $verified
        if($KeepOpen){$draftHash=Complete-TableRead24 $App24 $newDoc $draft $draftHash}
        Export-LiraDraft $App24 $newDoc $after $Seconds
        $report=Invoke-LoadPlan @('check',$import,$after)
        $report.rsn=$verified
        $report.roundtrip=$after
        $report.tables=$checks
        if($KeepOpen){
            $rechecked.rsn=$verified
            $cache24.tables=$rechecked
            Confirm-CleanView24 $App24 $newDoc $draft $draftHash
            $report.liveDigest=$draftHash
            $report.working=$draft
            $report.checkedBy='liveTablesAndText'
            if((Get-FileHash -LiteralPath $source).Hash -ne $sourceHash){throw 'Исходник изменился во время назначения нагрузок.'}
        }else{
            $newDoc.Close()
            $newDoc=$null
            $report.checkedBy='reopenedAndText'
        }
        Test-LiraTarget $TargetPath
        [IO.File]::Copy($draft,$TargetPath,$false)
        if((Get-FileHash -LiteralPath $draft).Hash -ne (Get-FileHash -LiteralPath $TargetPath).Hash){throw 'Контрольные суммы версии с нагрузками различаются.'}
        if($KeepOpen){
            # Убираем лишь предыдущую служебную копию после полного подтверждения новой.
            Confirm-CleanView24 $App24 $newDoc $draft $draftHash
            if($Original.PathName -eq $working -and !$Original.IsModified() -and
               (Get-FileHash -LiteralPath $working).Hash -eq $oldDigest -and (Get-ViewRecord24 $working $visible)){
                $Original.Close()
            }else{
                $notes.Add('Исходная вкладка изменилась во время импорта и оставлена открытой. Сверьте обе схемы.')
            }
            Confirm-View24 $App24 $newDoc $draft
        }
        return $report
    } finally {
        if (!$KeepOpen -and $null -ne $newDoc -and ($newDoc.PathName -eq $draft -or $newDoc.Title -eq "Plan24_$id")) { $newDoc.Close() }
    }
}
