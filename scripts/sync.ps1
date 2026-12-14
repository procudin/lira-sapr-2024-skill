# Подхват только по пути рабочей вкладки, который только что вернул status.
function Invoke-Sync24($App24,$Process24,[string]$File,$Units24,$Reply) {
    $record=Get-ViewRecord24 $File $Process24
    if(!$record){throw 'Для sync нужен точный path рабочей вкладки Live текущей задачи и сеанса. Проверьте status.'}
    if(!$App24.DocumentCount){throw 'Для подхвата нужна открытая рабочая вкладка.'}
    $document=$App24.ActiveDocument
    Confirm-View24 $App24 $document $File
    $dirty=[bool]$document.IsModified()
    if($dirty -and !$IncludeUnsaved){throw 'Есть несохранённые изменения. Сохраните их в ЛИРЕ или явно добавьте -IncludeUnsaved для подхвата с записью рабочей копии.'}
    if($document.SystemLabel -notin 2,3,5){throw 'Подхват проверяется для признаков схемы 2, 3 и 5.'}
    foreach($part in $File,[IO.Path]::GetDirectoryName($File),(Get-ViewRoot24)){
        $item=Get-Item -LiteralPath $part
        if($item.LinkType -or ($item.Attributes -band [IO.FileAttributes]::ReparsePoint)){
            throw 'Рабочая копия или её каталог ссылаются на другой объект.'
        }
    }
    if($record.source -eq $File -or ![IO.File]::Exists($record.source) -or
       (Get-FileHash -LiteralPath $record.source).Hash -ne $record.sourceHash){
        throw 'Предыдущая сохранённая версия изменилась вне рабочей вкладки. Сначала уточните, какую версию использовать.'
    }
    $disk=(Get-FileHash -LiteralPath $File).Hash
    $saved=$disk -ne $record.sha256
    $id=[guid]::NewGuid().ToString('N').Substring(0,12)
    $folder=if($ResultsDir){Get-AbsoluteFile $ResultsDir}else{Join-Path (Get-ViewRoot24) "sync_$id"}
    if(Test-Path -LiteralPath $folder){throw 'Для снимка sync нужен новый каталог.'}
    $next=if($OutFile){Get-AbsoluteFile $OutFile}else{Join-Path $folder "Sync24_$id.lir"}
    Test-LiraTarget $next
    $stem=[IO.Path]::GetFileNameWithoutExtension($next)
    foreach($item in $docs){
        if($item.title -eq $stem){throw 'Документ с таким именем уже открыт.'}
    }
    if($next -eq $folder -or $next -eq (Join-Path $folder "Backup24_$id.lir")){throw 'Конфликт имён копии и снимка.'}
    $null=[IO.Directory]::CreateDirectory($folder)
    if($OutFile){$null=[IO.Directory]::CreateDirectory([IO.Path]::GetDirectoryName($next))}
    $cache24.units=$Units24 | ConvertTo-Json -Compress
    Restore-ViewTables24 $record
    Save-LiraJson @{tables=$cache24.tables;inputs=$cache24.inputs;file=$record.source;sha256=$record.sourceHash} (Join-Path $folder 'before.json')
    # Предыдущие данные годятся исключительно для сравнения.
    $cache24.tables=[ordered]@{}
    $cache24.inputs=$null

    $backup=Join-Path $folder "Backup24_$id.lir"
    [IO.File]::Copy($File,$backup,$false)
    if((Get-FileHash -LiteralPath $backup).Hash -ne $disk){throw 'Версия на диске изменилась во время резервирования.'}
    Confirm-View24 $App24 $document $File
    if($document.IsModified() -ne $dirty){throw 'Состояние вкладки изменилось перед чтением. Повторите status.'}
    $text=Join-Path $folder 'source.txt'
    Export-LiraDraft $App24 $document $text $TimeoutSec
    $readback=Invoke-LoadPlan @('read',$text)
    Confirm-View24 $App24 $document $File
    if($document.IsModified() -and !$dirty){throw 'Схема изменилась во время экспорта. Проверьте вкладку.'}
    $snapshot=Get-ResultSnapshot $document $Units24 $stem $session24.version
    $cache24.inputs=$readback
    $readback.rsn=$snapshot.rsn

    # Временные таблицы могут установить IsModified даже без ручной правки.
    # Сравнение двух штатных экспортов выявляет параллельные изменения исходных данных.
    Confirm-View24 $App24 $document $File
    $check=Join-Path $folder 'verify.txt'
    Export-LiraDraft $App24 $document $check $TimeoutSec
    if((Get-FileHash -LiteralPath $text).Hash -ne (Get-FileHash -LiteralPath $check).Hash){
        throw "Исходные данные изменились между чтениями. Подхват остановлен. Снимки в $folder"
    }
    Confirm-View24 $App24 $document $File
    # В исходном тексте могут отсутствовать сочетания из таблицы 24.
    $again=Invoke-LiraDcl $document
    Assert-LiraDcl $snapshot.rsn $again
    if((Get-FileHash -LiteralPath $record.source).Hash -ne $record.sourceHash){throw 'Изменилась предыдущая версия.'}
    Confirm-View24 $App24 $document $File
    if((Get-FileHash -LiteralPath $File).Hash -ne $disk){throw 'Файл рабочей копии изменился во время подхвата.'}
    # Если файл изменился на диске, публикуем именно состояние из окна.
    if($saved -and !$document.IsModified()){$document.Save($false)}
    else{Save-WorkingView24 $App24 $document $File $disk}
    Confirm-View24 $App24 $document $File
    if($document.IsModified()){throw 'ЛИРА не подтвердила запись рабочей копии.'}
    $digest=(Get-FileHash -LiteralPath $File).Hash
    $publish=$dirty -or $saved -or [bool]$OutFile
    if(!$publish){
        $next=$record.source
        $snapshot.title=[IO.Path]::GetFileNameWithoutExtension($next)
    }
    $hash=if($publish){$digest}else{$record.sourceHash}
    $snapshot.sha256=$hash
    $readback.sha256=$hash
    Save-LiraJson $snapshot (Join-Path $folder 'model.json')
    Save-LiraJson $readback (Join-Path $folder 'readback.json')
    $summary=& python -B -X utf8 "$PSScriptRoot\live_diff.py" $folder
    if($LASTEXITCODE -or !$summary){throw "Ошибка сравнения. Проверьте снимки в $folder"}
    $delta=$summary | ConvertFrom-Json -Depth 40 -AsHashtable
    if(!$publish -and $delta.counts.Count){
        throw "Изменилась таблица без признака ручной правки. Проверьте $folder\changes.json и повторите sync с новым -OutFile."
    }
    Confirm-View24 $App24 $document $File
    if($document.IsModified() -or (Get-FileHash -LiteralPath $File).Hash -ne $digest){throw 'Схема снова изменилась. Выполните status.'}
    if($publish){
        Test-LiraTarget $next
        [IO.File]::Copy($File,$next,$false)
    }
    $fresh=Save-ViewState24 $App24 $document $File $next $Process24 $hash -ExpectedDigest $digest
    $Reply.status='ok'
    $Reply.file=$next
    $Reply.results=$folder
    $Reply.previous=$record.source
    $Reply.backup=$backup
    $Reply.savedChanges=$saved
    $Reply.includedUnsaved=$dirty
    $Reply.published=$publish
    $Reply.changes=$delta
    $Reply.session=[ordered]@{
        mode='Live';process=$Process24.process;window=$Process24.window;active=$File
        source=$next;reused=$true;closed=$false;isolated=$false;documentCount=$App24.DocumentCount
        tablesReused=$cache24.reused;tablesCreated=$cache24.created
    }
    if($fresh.Contains('result')){$Reply.session.result=$fresh.result}
    if($delta.unknown.Count){$notes.Add('Нет сопоставимого предыдущего снимка по части данных. См. changes.unknown.')}
    $Reply.messages=$notes.ToArray()
}
