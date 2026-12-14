#requires -Version 7.2
[CmdletBinding()]
param(
    [Parameter(Mandatory)][ValidateNotNullOrEmpty()][string[]]$Spec,
    [Parameter(Mandatory)][string]$OutDir,
    [ValidatePattern('^[A-Za-z0-9_-]{1,28}$')][string]$Name=('Case_'+[guid]::NewGuid().ToString('N').Substring(0,10)),
    [ValidateRange(1,2147483647)][int]$TimeoutSec=120,
    [ValidateSet('Live','Quiet','Shared')][string]$UiMode='Live',
    [switch]$NewView,
    [switch]$Archive,
    [switch]$DryRun,
    [switch]$SkipReactions
)
$ErrorActionPreference='Stop'
Set-StrictMode -Version 3
$entry=Join-Path $PSScriptRoot 'lira.ps1'
$dest=$ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutDir)
if($NewView -and $UiMode -ne 'Live'){throw 'Новая вкладка доступна только в режиме Live.'}
if(Test-Path -LiteralPath $dest){throw 'Укажите новый каталог. Предыдущий расчёт сохраняется.'}
if($Spec.Count -gt 1 -and ($Name.Length -gt 27 -or $Spec.Count -gt 99)){throw 'В серии до 99 заданий и до 27 символов в общем имени.'}
. "$PSScriptRoot\quiet.ps1"
. "$PSScriptRoot\study-run.ps1"

# Проверяем все варианты и разворачиваем селекторы до любого обращения к COM.
$sources=@(foreach($inputPath in $Spec){(Get-Item -LiteralPath $inputPath -ErrorAction Stop).FullName})
if(!$DryRun){
    $dirs=Get-ItemProperty -LiteralPath 'HKCU:\Software\LIRA SAPR\LIRA SAPR 2024\Directories'
}
$workItems=[Collections.Generic.List[object]]::new()
for($i=0;$i -lt $sources.Count;$i++){
    $label=if($sources.Count -gt 1){'{0}_{1:00}' -f $Name,($i+1)}else{$Name}
    $dir=if($sources.Count -gt 1){Join-Path $dest $label}else{$dest}
    if(!$DryRun){Test-LiraTarget (Join-Path $dir "$label.lir")}
    $output=& python -B -X utf8 "$PSScriptRoot\prepare.py" $sources[$i] $dir
    $code=$LASTEXITCODE
    if(!$output){throw 'Для подготовки требуется Python 3.10+.'}
    $parsed=$output | ConvertFrom-Json -AsHashtable
    if ($code -or $parsed.status -ne 'ok'){throw "Не удалось подготовить задание $label. $($parsed.message)"}
    $null=& $entry validate -Spec (Join-Path $dir 'model.json')
    $null=& $entry validate-loads -Spec (Join-Path $dir 'loads.json')
    $hashes=[ordered]@{}
    foreach($f in 'audit','model','loads','groups','study'){
        $hashes[$f]=(Get-FileHash -LiteralPath (Join-Path $dir "$f.json")).Hash
    }
    $workItems.Add([ordered]@{name=$label;folder=$dir;hashes=$hashes})
}
$settings=@{Jobs=$workItems.ToArray();Folder=$dest;TimeoutSec=$TimeoutSec;Archive=[bool]$Archive;SkipReactions=[bool]$SkipReactions}
$why=if($DryRun){'dryRun'}else{'run'}
if(!$DryRun){
    if($UiMode -eq 'Live'){
        $status=& $entry status | ConvertFrom-Json -AsHashtable
        if($status.running -and !$status.visible){
            $why='notVisible'
        }else{
            $active=@($status.documents|Where-Object {$_ -and $_.active})
            if(!$NewView -and $active.Count -and (!$active[0].workingCopy -or !$active[0].unchanged)){
                $why='anotherDocument'
            }else{
                $lock=[Threading.Mutex]::new($false,'Local\CodexLiraSapr2024Com')
                $held=$false
                try{
                    try{$held=$lock.WaitOne(0)}catch [Threading.AbandonedMutexException]{$held=$true}
                    if(!$held){throw 'Другая операция уже заняла COM ЛИРЫ.'}
                    $reply=Invoke-PreparedStudies @settings -Mode Live -NewView:$NewView
                }finally{
                    if($held){$lock.ReleaseMutex()}
                    $lock.Dispose()
                }
            }
        }
    }elseif($UiMode -eq 'Shared'){
        $reply=Invoke-PreparedStudies @settings
        $reply.session=[ordered]@{mode='Shared';isolated=$false}
    }else{
        try{
            $reply=Invoke-Job24 'study' $settings $TimeoutSec|ConvertFrom-Json -AsHashtable -Depth 70
        }catch{
            if(!$_.Exception.Data['Lira24Busy']){throw}
            $why='alreadyRunning'
        }
    }
    if($why -eq 'run'){
        Save-LiraJson $reply.session (Join-Path $dest 'session.json')
        $reply | ConvertTo-Json -Depth 70 -Compress
        return
    }
}
$prepared=@(foreach($j in $workItems){Get-PreparedRecord $j})
$reply=Get-StudySummary $prepared $dest
$reply.reason=$why
$reply.session=[ordered]@{mode='Offline';started=$false}
$reply | ConvertTo-Json -Depth 25 -Compress
