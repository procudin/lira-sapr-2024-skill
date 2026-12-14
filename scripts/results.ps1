# Подготовка автономной выгрузки на основе только что рассчитанной копии.
function Get-ResultSnapshot($Document,$Units,[string]$Title,[string]$Version) {
    $ids=@(2,3,4,9,10,22,25)
    if($Document.SystemLabel -in 2,5){$ids+=14,15,17,28}
    if($Document.SystemLabel -in 2,3,5) { $ids+=24 }
    $snapshot=Get-LiraSnapshot $Document $ids
    $snapshot.units=$Units
    $snapshot.title=$Title
    $snapshot.version=$Version
    $snapshot.systemLabel=$Document.SystemLabel
    $snapshot.loadValues=$Document.LoadsValsType
    return $snapshot
}

function Save-LiraJson($Object,[string]$FileName) {
    $encoded=ConvertTo-Json -InputObject $Object -Depth 40 -Compress
    $stream=[IO.File]::Open($FileName,'CreateNew','Write','None')
    try {
        $bytes=[Text.Encoding]::UTF8.GetBytes($encoded)
        $stream.Write($bytes,0,$bytes.Length)
    }finally{$stream.Dispose()}
}

function Invoke-LiraArchive($App24,[string]$File,[string]$Destination,[int]$Seconds,$Run) {
    # Штатный архив ЛИРЫ содержит служебное оглавление 0.
    # Его нужно открывать в ЛИРЕ, не распаковывать как обычную папку.
    $name=[IO.Path]::GetFileNameWithoutExtension($File)
    if($name -notmatch '^[a-zA-Z0-9_-]+$') { throw 'Для переносимого архива задайте имя результата латиницей, цифрами, дефисом или подчёркиванием.' }
    $final=Join-Path $Destination "$name.zip"
    $tmp=Join-Path $Destination ("Packing_"+[guid]::NewGuid().ToString('N').Substring(0,10)+'.zip')
    if((Test-Path -LiteralPath $final) -or (Test-Path -LiteralPath $tmp)){throw 'Имя архива уже занято.'}
    $expected=@{}
    $expected["$name.lir"]=(Get-FileHash -LiteralPath $File).Hash
    $expected["$($name)_01.$name"]=(Get-FileHash -LiteralPath $Run.protocol).Hash
    foreach($path in $Run.files) {
        if($path -like '*.full.csv'){$expected[[IO.Path]::GetFileName($path)]=(Get-FileHash -LiteralPath $path).Hash}
    }
    $App24.StartZip($File,$tmp,3)
    $timer=[Diagnostics.Stopwatch]::StartNew()
    $zip=$null
    while($timer.Elapsed.TotalSeconds -lt $Seconds) {
        Start-Sleep -Milliseconds 180
        if(![IO.File]::Exists($tmp)) {continue}
        try{
            $test=[IO.File]::Open($tmp,'Open','Read','None')
            $test.Dispose()
            $zip=[IO.Compression.ZipFile]::OpenRead($tmp)
            break
        } catch [IO.IOException] {continue}
          catch [IO.InvalidDataException] {continue}
    }
    if(!$zip) {throw "Истекло время ожидания архива. Проверьте незавершённый файл $tmp."}
    try{
        if(!$zip.GetEntry('0')){throw 'Нет служебного оглавления архива ЛИРЫ.'}
        $entries=$zip.Entries.Count
        foreach($e in $zip.Entries){
            if($expected.ContainsKey($e.FullName)){
                $stream=$e.Open()
                try{
                    if((Get-FileHash -InputStream $stream).Hash -ne $expected[$e.FullName]) {throw "Не совпал файл внутри архива $($e.FullName)."}
                }finally{$stream.Dispose()}
                $expected.Remove($e.FullName)
            }
        }
        if($expected.Count){throw "Нет файлов в архиве ЛИРЫ. $($expected.Keys -join ', ')"}
    } finally { $zip.Dispose() }
    [IO.File]::Move($tmp,$final)
    return [ordered]@{file=$final; entries=$entries; sha256=(Get-FileHash -LiteralPath $final).Hash; verified=$true}
}

function Invoke-OfflineCheck([string]$FileName,[string[]]$Arguments,[string]$OutputPath) {
    $text=& python -B -X utf8 (Join-Path $PSScriptRoot $FileName) @Arguments
    $code=$LASTEXITCODE
    if(!$text){throw "Нет ответа от $FileName, код $code."}
    $check=($text -join [Environment]::NewLine) | ConvertFrom-Json -Depth 40 -AsHashtable
    Save-LiraJson $check $OutputPath
    if($code -and $check.status -eq 'ok'){throw "Неожиданный код завершения $FileName, $code."}
    return $check
}

function Complete-LiraAnalysis($App24,$Snapshot,$Run,$Reply,[string]$Directory,[string]$File,[string]$SpecPath,
                               [bool]$MakeReport,[bool]$MakeReactions,[bool]$MakeArchive,[int]$Seconds) {
    $name=[IO.Path]::GetFileNameWithoutExtension($File)
    $problems=[Collections.Generic.List[string]]::new()
    $folder=$Directory
    if($Snapshot) {
        $Snapshot.sha256=(Get-FileHash -LiteralPath $File).Hash
        Save-LiraJson $Snapshot (Join-Path $folder 'model.json')
        $Reply.snapshot=Join-Path $folder 'model.json'
        $inputText=Join-Path $folder 'input.txt'
        $nativeInput=Join-Path $dirs.DataDirectory "$name.txt"
        if([IO.File]::Exists($nativeInput)) {
            [IO.File]::Copy($nativeInput,$inputText,$false)
            try {
                $read=Invoke-LoadPlan @('read',$inputText)
                if($Snapshot.Contains('rsn')){$read.rsn=$Snapshot.rsn}
                if($live){$cache24.inputs=$read}
                $read.sha256=$Snapshot.sha256
                Save-LiraJson $read (Join-Path $folder 'readback.json')
            }catch {
                if($SpecPath -or $MakeReactions){$problems.Add($_.Exception.Message)}else{$notes.Add($_.Exception.Message)}
            }
        } elseif($SpecPath -or $MakeReactions) {$problems.Add('Не найден входной файл решателя.')}
    }
    if($SpecPath){
        $saved=Join-Path $folder 'plan.json'
        [IO.File]::Copy($SpecPath,$saved,$false)
        $check=Invoke-OfflineCheck 'check_rsn.py' @($saved,$folder) (Join-Path $folder 'check.json')
        $Reply.verification=$check
        if ($check.status -ne 'ok') { $problems.Add('Не подтверждено совпадение с планом. См. check.json.') }
    }
    if($MakeReactions) {
        $reactionFile=Join-Path $folder 'reactions.json'
        $check=Invoke-OfflineCheck 'reactions.py' @($folder) $reactionFile
        $Reply.reactions=[ordered]@{file=$reactionFile;status=$check.status}
        foreach($k in 'max_abs','counts','warnings','errors'){if($check.Contains($k)){$Reply.reactions[$k]=$check[$k]}}
        if($check.status -ne 'ok'){$problems.Add('Проверка опорных реакций требует внимания. См. reactions.json.')}
    }
    if($MakeReport){
        $html=Join-Path $folder 'report.html'
        $shown=& python -B -X utf8 "$PSScriptRoot\report.py" $folder $html
        if($LASTEXITCODE -or !$shown){$problems.Add('Не удалось создать отчёт.')}
        else{$Reply.report=$shown|ConvertFrom-Json -AsHashtable}
    }
    if($MakeArchive){
        try{$Reply.archive=Invoke-LiraArchive $App24 $File $folder $Seconds $Run}
        catch{$problems.Add($_.Exception.Message)}
    }
    if($problems.Count){
        $Run.status='incomplete'
        $Run.message=($problems -join ' ')
    }
}
