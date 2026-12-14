#requires -Version 7.2
[CmdletBinding()]
param([Parameter(Mandatory)][string]$JobFile)
$ErrorActionPreference='Stop'
Set-StrictMode -Version 3
. "$PSScriptRoot\quiet.ps1"
$response=[ordered]@{reply=$null;error='';location='';process=$null}
$owned=$false
$held=$false
$lock=$null
$global:Lira24PrivateApp=$null
try{
    $job=Get-Content -Raw -LiteralPath $JobFile -Encoding utf8|ConvertFrom-Json -AsHashtable
    if($job.name -notmatch '^LiraJob_[a-f0-9]{32}$' -or [IO.Path]::GetFileNameWithoutExtension($JobFile) -ne $job.name){
        throw 'Ожидался внутренний файл фонового задания.'
    }
    Add-Type -Path "$PSScriptRoot\WorkerDesk.cs"
    if($job.name -cne [Study24.WorkerDesk]::Current()){throw 'Фоновый рабочий стол не подтверждён.'}
    if($job.entry -notin 'lira','study'){throw 'Неизвестный сценарий.'}
    Set-Location -LiteralPath $job.cwd
    $lock=[Threading.Mutex]::new($false,'Local\CodexLiraSapr2024Com')
    try{$held=$lock.WaitOne(0)}catch [Threading.AbandonedMutexException]{$held=$true}
    if(!$held){throw 'Другая операция уже заняла COM ЛИРЫ.'}
    $pre=Get-Session24
    if($pre.running){throw 'Обнаружена открытая ЛИРА. Фоновая работа отменена.'}
    $global:Lira24PrivateApp=New-Object -ComObject $pre.progId
    $timer=[Diagnostics.Stopwatch]::StartNew()
    do{
        $state=Get-Session24
        if($state.processes.Count -eq 1){
            $id24=$state.processes[0]
            $expected="^"+$id24+"\|Afx:[^|]*\|.*(?:ЛИРА|LIRA).*2024"
            $windows=@([Study24.WorkerDesk]::Windows())
            if($windows -match $expected){
                $owned=$true
                $response.process=$id24
                break
            }
        }
        Start-Sleep -Milliseconds 140
    }while($timer.Elapsed.TotalSeconds -lt 6)
    if(!$owned -or $global:Lira24PrivateApp.DocumentCount -ne 0){throw 'Нет подтверждения свободной ЛИРЫ в отдельном сеансе. Документы оставлены без изменений.'}
    $args24=$job.parameters
    if($job.entry -eq 'study'){
        . "$PSScriptRoot\study-run.ps1"
        $response.reply=Invoke-PreparedStudies @args24
    }else{
        $args24['UiMode']='Shared'
        $reply=& "$PSScriptRoot\lira.ps1" @args24
        $response.reply=($reply -join [Environment]::NewLine) | ConvertFrom-Json -AsHashtable -Depth 70
    }
} catch {
    $response.error=$_.Exception.Message
    $response.location=$_.ScriptStackTrace
} finally {
    # Документы закрывает их владелец, только в пределах этой операции.
    if($owned -and $global:Lira24PrivateApp){
        try {
            if ($global:Lira24PrivateApp.DocumentCount -eq 0){
                $global:Lira24PrivateApp.UnLock()
            }else{
                $response.error+=" В фоновом сеансе есть незакрытый документ. Процесс $($response.process)."
            }
        } catch { $response.error+=" Не удалось подтвердить остановку своего экземпляра. $($_.Exception.Message)" }
    }
    $global:Lira24PrivateApp=$null
    if($held){$lock.ReleaseMutex()}
    if($lock){$lock.Dispose()}
    [IO.File]::WriteAllText("$JobFile.out",(ConvertTo-Json -InputObject $response -Compress -Depth 75))
}
if($response.error){exit 1}
