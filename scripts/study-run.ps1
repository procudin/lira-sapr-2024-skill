# Внутренняя часть study.ps1. Сеанс создан вызывающей стороной.
. "$PSScriptRoot\results.ps1"

function Get-PreparedRecord($Job){
    $audit=Get-Content -LiteralPath (Join-Path $Job.folder 'audit.json') -Raw -Encoding utf8 | ConvertFrom-Json -AsHashtable
    return [ordered]@{action='study';status='prepared';name=$Job.name;folder=$Job.folder;audit=$audit}
}

function Get-StudySummary($Items,[string]$Folder) {
    if($Items.Count -eq 1){return $Items[0]}
    $status='ok'
    foreach($row in $Items){
        if($row.status -notin 'ok','review','prepared'){$status=$row.status; break}
        if($row.status -ne 'ok'){$status=$row.status}
    }
    return [ordered]@{action='series';status=$status;folder=$Folder;count=$Items.Count;items=@($Items)}
}

function Get-FrameRevision24($Job,$Entry,$Inputs) {
    $state=& $Entry status | ConvertFrom-Json -AsHashtable
    $active=@($state.documents|Where-Object {$_ -and $_.active -and $_.workingCopy -and $_.unchanged})
    if($active.Count -ne 1){return}
    $tab=$active[0]
    $meta="$($tab.path).study.json"
    if(![IO.File]::Exists($meta)){return}
    $old=Get-Content -LiteralPath $meta -Raw -Encoding utf8 | ConvertFrom-Json -AsHashtable
    if($old.source -ne $tab.source -or $old.loads -ne $Job.hashes.loads -or
       ![IO.File]::Exists($old.model) -or ![IO.File]::Exists($old.source) -or
       (Get-FileHash -LiteralPath $old.model).Hash -ne $old.hash -or
       (Get-FileHash -LiteralPath $old.source).Hash -ne $old.digest){return}
    $data=& python -B -X utf8 "$PSScriptRoot\prepare.py" changes $old.model $Inputs
    if($LASTEXITCODE){throw 'Не удалось сопоставить варианты.'}
    $diff=$data|ConvertFrom-Json -AsHashtable
    if(!$diff.compatible){return}
    return [ordered]@{source=$old.source;rows=$diff.rows;count=$old.count;units=$state.units}
}

function Save-FrameRevision24($Job,$Result,$Inputs) {
    $path=$Result.session.active
    $file=$Result.session.source
    $info=[ordered]@{source=$file;digest=(Get-FileHash -LiteralPath $file).Hash;model=$Inputs;hash=$Job.hashes.model;loads=$Job.hashes.loads;count=$Result.loadCount}
    $tmp="$path.$([guid]::NewGuid().ToString('N')).tmp"
    Save-LiraJson $info $tmp
    [IO.File]::Move($tmp,"$path.study.json",$true)
}

function Invoke-PreparedStudy($Job,[int]$TimeoutSec,[bool]$SkipReactions,[string]$Mode,[bool]$NewView,[bool]$Archive) {
    $entry=Join-Path $PSScriptRoot 'lira.ps1'
    $name=$Job.name
    $dest=$Job.folder
    foreach($f in 'audit','model','loads','groups','study'){
        $path=Join-Path $dest "$f.json"
        if((Get-FileHash -LiteralPath $path).Hash -ne $Job.hashes[$f]){throw "Изменился подготовленный файл $path."}
    }
    $reply=Get-PreparedRecord $Job
    $audit=$reply.audit
    $inputs=Join-Path $dest 'model.json'
    $plan=Join-Path $dest 'loads.json'
    if($Mode -ne 'Live'){
        $state=& $entry status -UiMode Shared | ConvertFrom-Json -AsHashtable
        if($state.documents.Count){throw 'Для расчёта нужен свободный сеанс. Подготовленные входные файлы сохранены.'}
    }
    $suffix=[guid]::NewGuid().ToString('N').Substring(0,12)
    $aux=Join-Path $dest 'work'
    $label=$name.Substring(0,[Math]::Min(11,$name.Length))
    $geometry=Join-Path $aux "$($label)_G_$suffix.lir"
    $loaded=Join-Path $aux "$($label)_L_$suffix.lir"
    $result=Join-Path $dest "$Name.lir"
    $csv=Join-Path $dest 'results'
    $reuse=$null
    if($Mode -eq 'Live' -and !$NewView -and $audit.systemLabel -in 2,5){
        $reuse=Get-FrameRevision24 $Job $entry $inputs
    }
    if($reuse){
        $reply.loadCount=$reuse.count
        $reply.units=$reuse.units
        if($reuse.rows.Count){
            $null=[IO.Directory]::CreateDirectory($aux)
            $change=Join-Path $aux 'move.json'
            Save-LiraJson @{nodes=$reuse.rows} $change
            $r=& $entry edit -Path $reuse.source -Spec $change -OutFile $loaded -UiMode Live -Scratch $aux | ConvertFrom-Json -AsHashtable
            if($r.status -ne 'ok'){throw 'Проверьте предупреждения при редактировании рамы.'}
            $reply.changedNodes=@($reuse.rows|ForEach-Object {$_[0]})
            $reply.checkedTables=$r.verifiedTables
            $reply.method='moveNodes'
        }else{
            $loaded=$reuse.source
            $reply.method='sameModel'
        }
    }else{
        $reply.method='build'
        $r=& $entry create -UiMode $Mode -NewView:$NewView -Spec $inputs -OutFile $geometry -Scratch $aux | ConvertFrom-Json -AsHashtable
        if($r.status -ne 'ok'){throw "Прочитайте предупреждения при создании модели. $($r.messages -join ' ')"}
        $reply.units=$r.units
        $reply.created=$r.verifiedTables
        $l=& $entry loads -UiMode $Mode -Path $geometry -Spec $plan -OutFile $loaded -Scratch $aux -TimeoutSec $TimeoutSec | ConvertFrom-Json -AsHashtable
        if($l.status -ne 'ok' -or !$l.loads.verified){throw "Проверьте назначение нагрузок. $($l.messages -join ' ')"}
        $reply.loadCount=$l.loads.loadCount
    }
    $checkSupport=($audit.systemLabel -in 2,5 -and !$SkipReactions)
    $calc=& $entry solve -UiMode $Mode -Path $loaded -Spec $plan -OutFile $result -ResultsDir $csv -Report -Archive:$Archive -Reactions:$checkSupport -TimeoutSec $TimeoutSec | ConvertFrom-Json -AsHashtable -Depth 30
    if($Mode -eq 'Live'){
        $reply.session=$calc.session
        $reply.session.solveTables=@{created=$calc.session.tablesCreated;reused=$calc.session.tablesReused}
        if($reply.method -eq 'moveNodes'){
            $reply.session.changeTables=@{created=$r.session.tablesCreated;reused=$r.session.tablesReused}
        }
        if($reuse){
            $reply.session.reusedGeometry=$true
            $reply.session.reusedLoads=$true
        }else{
            $reply.session.steps=@($r.session.process,$l.session.process,$calc.session.process)
            $reply.session.geometry=$r.session.active
            $reply.session.loaded=$l.session.active
            if($r.session.process -ne $calc.session.process -or $l.session.process -ne $calc.session.process){throw 'В ходе подготовки сменилась ЛИРА.'}
        }
        if($calc.status -eq 'ok' -and $audit.systemLabel -in 2,5){Save-FrameRevision24 $Job $reply $inputs}
    }
    $reply.status=$calc.status
    if ($reply.status -eq 'ok' -and ($calc.messages.Count -or $audit.warningCount)){$reply.status='review'}
    $reply.file=$calc.file
    $reply.analysis=$calc.analysis
    foreach($field in 'verification','archive','report','reactions','messages'){if($calc.Contains($field)){$reply[$field]=$calc[$field]}}
    $manifest=Join-Path $dest 'run.json'
    Save-LiraJson $reply $manifest
    return $reply
}

function Invoke-PreparedStudies([object[]]$Jobs,[string]$Folder,[int]$TimeoutSec,[bool]$SkipReactions,[string]$Mode='Shared',[switch]$NewView,[bool]$Archive=$false) {
    $items=[Collections.Generic.List[object]]::new()
    foreach($job24 in $Jobs) {
        $r=Invoke-PreparedStudy $job24 $TimeoutSec $SkipReactions $Mode ($NewView -and !$items.Count) $Archive
        $items.Add($r)
        if($r.status -notin 'ok','review'){break}
    }
    $result=Get-StudySummary $items.ToArray() $Folder
    if($Jobs.Count -gt 1 -and $items.Count -eq 1){
        $result=[ordered]@{action='series';status=$result.status;folder=$Folder;count=1;items=@($result)}
    }
    if($Jobs.Count -gt 1){
        if($Mode -eq 'Live'){
            $result.session=[ordered]@{mode='Live';process=$r.session.process;window=$r.session.window;requests=$items.Count;active=$r.session.active;source=$r.session.source;closed=$false;isolated=$false}
            if($r.session.Contains('result')){$result.session.result=$r.session.result}
        }
        $result.requested=$Jobs.Count
        Save-LiraJson $result (Join-Path $Folder 'series.json')
    }
    return $result
}
