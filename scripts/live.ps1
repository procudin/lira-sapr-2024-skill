# Рабочие документы Live отделены от исходников и от опубликованных версий.
# Полный путь, процесс, время запуска и хеш защищают от записи в чужую вкладку.
function Get-ViewRoot24 {
    Join-Path $PWD.ProviderPath 'work\lira24_live'
}

function New-ViewFile24([string]$Label) {
    $id=[guid]::NewGuid().ToString('N').Substring(0,12)
    $label=($label -replace '[^\p{L}0-9_-]','_')
    $label=$label.Substring(0,[math]::Min(13,$label.Length))
    if(!$label){$label='Model'}
    $file=Join-Path (Get-ViewRoot24) "$id\LV_$($label)_$id.lir"
    Test-LiraTarget $file
    $null=[IO.Directory]::CreateDirectory([IO.Path]::GetDirectoryName($file))
    return $file
}

function Get-ViewProcess24 {
    $session=Get-Session24
    if($session.processes.Count -ne 1){throw 'Ожидался один доступный процесс ЛИРА-САПР 2024.'}
    $proc=Get-Process -Id $session.processes[0]
    if(!$proc.MainWindowHandle){throw 'ЛИРА-САПР 2024 занята другим сеансом или ещё запускается. Окно не переключалось.'}
    return [ordered]@{process=$proc.Id;start=$proc.StartTime.ToUniversalTime().Ticks.ToString();window=$proc.MainWindowHandle.ToInt64()}
}

function Get-ViewRecord24([string]$File,$Process24) {
    if(!$File){return}
    $leaf=[IO.Path]::GetFileName($File)
    if($leaf -notmatch '^LV_[\p{L}0-9_-]{1,13}_([a-f0-9]{12})\.lir$'){return}
    $expected=Join-Path (Get-ViewRoot24) "$($Matches[1])\$leaf"
    if($File -ne $expected -or ![IO.File]::Exists("$File.live.json")){return}
    $info=Get-Content -LiteralPath "$File.live.json" -Raw -Encoding utf8 | ConvertFrom-Json -AsHashtable
    if($info.file -ne $File -or $info.process -ne $Process24.process -or $info.start -ne $Process24.start){return}
    return $info
}

function Confirm-View24($App24,$Document,[string]$File) {
    if(!$Document -or !$App24.DocumentCount -or $App24.ActiveDocument.PathName -ne $File -or $Document.PathName -ne $File){
        throw 'Активная рабочая копия сменилась. Возврат к предыдущему документу не выполнялся.'
    }
}

function Save-ViewState24($App24,$Document,[string]$File,[string]$Source,$Process24,[string]$SourceHash,[string]$ResultFile='',[string]$ExpectedDigest='') {
    Confirm-View24 $App24 $Document $File
    if($Document.IsModified()){throw 'ЛИРА сообщает о несохранённых изменениях рабочей копии. Проверьте документ.'}
    if((Get-FileHash -LiteralPath $Source).Hash -ne $SourceHash){throw 'Сохранённая версия изменилась во время работы.'}
    $record=[ordered]@{
        process=$Process24.process;start=$Process24.start;file=$File;source=$Source
        sha256=(Get-FileHash -LiteralPath $File).Hash;sourceHash=$SourceHash
    }
    if($ExpectedDigest -and $record.sha256 -ne $ExpectedDigest){throw 'Вкладка изменена после создания снимка. Сначала проверьте status и ручные правки.'}
    if($ResultFile){
        $record.result=$ResultFile
        $record.resultHash=(Get-FileHash -LiteralPath $ResultFile).Hash
    }else{
        $previous=Get-ViewRecord24 $File $Process24
        if($previous -and $previous.source -eq $Source -and $previous.sourceHash -eq $SourceHash -and $previous.Contains('result')){
            $record.result=$previous.result
            $record.resultHash=$previous.resultHash
        }
    }
    Save-ViewTables24 $record
    $temp="$File.$([guid]::NewGuid().ToString('N')).tmp"
    Save-LiraJson $record $temp
    Confirm-View24 $App24 $Document $File
    if($Document.IsModified() -or (Get-FileHash -LiteralPath $File).Hash -ne $record.sha256){
        throw 'Во время записи состояния вкладка изменилась. Новый снимок не привязан.'
    }
    [IO.File]::Move($temp,"$File.live.json",$true)
    return $record
}

function Save-WorkingView24($App24,$Document,[string]$File,[string]$PreviousHash) {
    Confirm-View24 $App24 $Document $File
    if($PreviousHash -and (Get-FileHash -LiteralPath $File).Hash -ne $PreviousHash){throw 'Файл рабочей копии изменился извне. Запись отменена.'}
    # Создание и удаление временной таблицы для чтения тоже ставит флаг IsModified.
    # Очищаем его сохранением исключительно технической рабочей копии.
    if($Document.IsModified()){$Document.Save($false)}
    Confirm-View24 $App24 $Document $File
    if($Document.IsModified()){throw 'ЛИРА не подтвердила сохранение рабочей копии.'}
}

function Confirm-CleanView24($App24,$Document,[string]$File,[string]$Digest) {
    Confirm-View24 $App24 $Document $File
    if($Document.IsModified() -or (Get-FileHash -LiteralPath $File).Hash -ne $Digest){
        throw 'Вкладка изменилась во время команды. Проверьте status и ручные правки.'
    }
}

# Сразу после чтения таблиц, до экспорта и запуска внешних процессов.
function Complete-TableRead24($App24,$Document,[string]$File,[string]$Digest) {
    if($cache24.created){
        Save-WorkingView24 $App24 $Document $File $Digest
        $Digest=(Get-FileHash -LiteralPath $File).Hash
    }
    Confirm-CleanView24 $App24 $Document $File $Digest
    return $Digest
}

function Set-LiveSession24($Session,[string]$Active,[string]$Source,$Cache) {
    # Даже при timeout/stopped оставляем сведения о задании, без обращения к COM.
    $Session.active=$Active
    $Session.source=$Source
    $Session.tablesReused=$Cache.reused
    $Session.tablesCreated=$Cache.created
}

function Get-CurrentView24($App24,$Process24,[string]$Source,[string]$Hash,[bool]$NewView,[bool]$Create,[bool]$DisplayOnly=$false) {
    if(!$App24.DocumentCount){return}
    $current=$App24.ActiveDocument
    if(!$current){throw 'Нет активного документа. Проверьте состояние окна ЛИРЫ.'}
    $entry=Get-ViewRecord24 $current.PathName $Process24
    if($NewView){return}
    if(!$entry){throw 'Активна другая схема. Для новой отдельной рабочей копии явно укажите -NewView. Открытые проекты оставлены без изменений.'}
    if($current.IsModified() -or (Get-FileHash -LiteralPath $entry.file).Hash -ne $entry.sha256){
        throw 'Рабочая копия изменена вручную. Для явного подхвата используйте sync с путём активной рабочей копии. Автоматическое продолжение отменено.'
    }
    if($Create){return}
    if($DisplayOnly -and $entry.Contains('result') -and $entry.result -eq $Source -and $entry.resultHash -eq $Hash){
        return $entry
    }
    if($Source -ne $entry.source -and $Source -ne $entry.file){
        throw 'Другая версия уже открыта. Укажите её сохранённый путь или явно начните отдельную копию с -NewView.'
    }
    if($Source -eq $entry.source -and $Hash -ne $entry.sourceHash){throw 'Исходник на диске изменился. Открытая копия ему больше не соответствует.'}
    return $entry
}

function Set-LiraFocus24($App24,$Document,[string]$File,[int]$CaseNumber,[int[]]$Nodes,[int[]]$Elements,[bool]$Clear) {
    Confirm-View24 $App24 $Document $File
    if($CaseNumber){
        $Document.CurrentLoadCase=$CaseNumber
        if($Document.CurrentLoadCase -ne $CaseNumber){throw "ЛИРА не подтвердила загружение $CaseNumber."}
    }
    $flags=[Reflection.BindingFlags]::InvokeMethod
    foreach($part in 0,1){
        if($Clear) {
            $null=$Document.GetType().InvokeMember('Unselect',$flags,$null,$Document,([object[]]@('all',[int]$part)))
        }
        $ids=if($part){$Nodes}else{$Elements}
        if($ids){
            $missing=$Document.GetType().InvokeMember('Select',$flags,$null,$Document,([object[]]@(($ids -join ' '),[int]$part)))
            if($missing){$notes.Add("Не удалось выделить объекты $missing")}
        }
    }
}

function Restore-ViewTables24($Record24) {
    $file="$($Record24.file).tables.json"
    if(!$Record24.Contains('tableHash') -or ![IO.File]::Exists($file)){return}
    if((Get-FileHash -LiteralPath $file).Hash -ne $Record24.tableHash){return}
    $saved=Get-Content -LiteralPath $file -Raw -Encoding utf8 | ConvertFrom-Json -AsHashtable -Depth 40
    if($saved.sha256 -ne $Record24.sha256 -or $saved.units -ne $cache24.units){return}
    $cache24.tables=$saved.tables
    if($saved.Contains('inputs')){$cache24.inputs=$saved.inputs}
}

function Save-ViewTables24($Record24) {
    if(!$cache24.tables.Count){return}
    $file="$($Record24.file).tables.json"
    $tmp="$file.$([guid]::NewGuid().ToString('N')).tmp"
    $data=@{sha256=$Record24.sha256;units=$cache24.units;tables=$cache24.tables}
    if($cache24.inputs){
        $data.inputs=@{units=$cache24.inputs.units;length=$cache24.inputs.length;loads=$cache24.inputs.loads;rsuRows=$cache24.inputs.rsuRows}
    }
    Save-LiraJson $data $tmp
    $Record24.tableHash=(Get-FileHash -LiteralPath $tmp).Hash
    [IO.File]::Move($tmp,$file,$true)
}
