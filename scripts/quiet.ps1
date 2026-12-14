# Отдельный неактивный рабочий стол на срок одной операции. Окно пользователя не сворачивается.
function Get-Session24 {
    if(!$IsWindows -or ![Environment]::Is64BitProcess){throw 'Нужен PowerShell 7 x64 под Windows.'}
    $prog='LiraSapr.Application.2024'
    $cls=(Get-Item -LiteralPath "Registry::HKEY_CLASSES_ROOT\$prog\CLSID").GetValue('')
    $exe=(Get-Item -LiteralPath "Registry::HKEY_CLASSES_ROOT\CLSID\$cls\LocalServer32").GetValue('').Trim('"')
    $ver=(Get-Item -LiteralPath $exe).VersionInfo
    if($ver.FileMajorPart -ne 2024 -or $exe -notmatch '\\x64\\LiraSapr\.exe$'){throw "Проверьте регистрацию ЛИРА-САПР 2024 x64. $exe"}
    $currentSession=[Diagnostics.Process]::GetCurrentProcess().SessionId
    $apps=@(Get-Process -Name LiraSapr -ErrorAction SilentlyContinue | Where-Object {
        $_.SessionId -eq $currentSession -and (!$_.Path -or $_.Path -eq $exe)
    })
    $dirs=Get-ItemProperty -LiteralPath 'HKCU:\Software\LIRA SAPR\LIRA SAPR 2024\Directories'
    return [ordered]@{
        action='status'; version=$ver.FileVersion; progId=$prog; executable=$exe
        running=[bool]$apps.Count; processes=@($apps | ForEach-Object Id)
        workDirectory=$dirs.WorkDirectory; dataDirectory=$dirs.DataDirectory
        units=$null; documents=$null; mode='Quiet'; isolatedReady=(!$apps.Count)
    }
}

function Test-LiraTarget([string]$Name) {
    if ([IO.Path]::GetExtension($Name) -ine '.lir') { throw 'Укажите файл .lir.' }
    $stem=[IO.Path]::GetFileNameWithoutExtension($Name)
    if ($stem -notmatch '^[\p{L}0-9_-][\p{L}0-9 _-]{0,29}$' -or $stem.EndsWith(' ')) { throw 'Имя копии должно содержать 1–30 букв, цифр, пробелов, дефисов или подчёркиваний.' }
    if (Test-Path -LiteralPath $Name) { throw "Файл уже существует. Выберите новое имя вместо $Name." }
    $container=[IO.Path]::GetDirectoryName($Name)
    if ([IO.Directory]::Exists($container) -and (Get-ChildItem -LiteralPath $container -Filter "${stem}_Backup*.~lir" -Force | Select-Object -First 1)) {
        throw "Уже существует резервная копия $stem. Укажите другое имя."
    }
    foreach ($dir in @($dirs.WorkDirectory,$dirs.DataDirectory)) {
        if (![IO.Directory]::Exists($dir)) { throw "Недоступен каталог ЛИРЫ $dir." }
        $used=Get-ChildItem -LiteralPath $dir -Filter "$stem*" -Force | Where-Object { $_.Name -match ('^'+[regex]::Escape($stem)+'(?:[.#]|_(?:01c?|24|25|pv)\.)') } | Select-Object -First 1
        if ($used) { throw "Для $stem уже имеются файлы в папках ЛИРЫ. Выберите другое имя." }
    }
}
function Invoke-Job24([string]$Entry,$Parameters,[int]$Seconds) {
    $hostGuard=[Threading.Mutex]::new($false,'Local\CodexLiraSapr2024Job')
    $acquired=$false
    $desk=$null
    try {
        try {$acquired=$hostGuard.WaitOne([TimeSpan]::FromSeconds([math]::Min($Seconds,120)))}
        catch [Threading.AbandonedMutexException] {$acquired=$true}
        if(!$acquired){throw 'Другая задача навыка ЛИРЫ ещё выполняется. Новый сеанс не запускался.'}
        $session=Get-Session24
        if($session.running) {
            $occupied=[InvalidOperationException]::new('ЛИРА-САПР 2024 уже запущена. Фоновая операция не подключалась к открытому окну. Режим -UiMode Shared работает в видимом сеансе.')
            $occupied.Data['Lira24Busy']=$true
            throw $occupied
        }
        if(!('Study24.WorkerDesk' -as [type])){Add-Type -Path "$PSScriptRoot\WorkerDesk.cs"}
        $desk=[Study24.WorkerDesk]::new()
        $cwd=$PWD.ProviderPath
        $queue=Join-Path $cwd 'work\lira24_jobs'
        $null=[IO.Directory]::CreateDirectory($queue)
        $job=Join-Path $queue ($desk.Name+'.json')
        $options=[ordered]@{}
        foreach ($k in $Parameters.Keys) {
            if ($k -in 'UiMode','Verbose','Debug','ErrorAction','WarningAction','InformationAction','ProgressAction',
                'WarningVariable','InformationVariable','ErrorVariable','OutVariable','OutBuffer','PipelineVariable') {continue}
            $v=$Parameters[$k]
            if($v -is [Management.Automation.SwitchParameter]){$v=[bool]$v}
            $options[$k]=$v
        }
        $info=@{name=$desk.Name;entry=$Entry;cwd=$cwd;parameters=$options}
        $stream=[IO.File]::Open($job,'CreateNew','Write','None')
        try {
            $bytes=[Text.Encoding]::UTF8.GetBytes((ConvertTo-Json -InputObject $info -Compress -Depth 10))
            $stream.Write($bytes,0,$bytes.Length)
        }finally{$stream.Dispose()}
        $pwsh=Join-Path $PSHOME 'pwsh.exe'
        $count=if($Entry -eq 'study'){$options.Jobs.Count}else{1}
        $limit=100L+(60L+[long]$Seconds*5)*$count
        try{
            $exitCode=$desk.Run($pwsh,"$PSScriptRoot\worker.ps1",$job,$cwd,$limit)
        }catch{
            $windows=@($desk.ChildWindows()|Where-Object {$_ -match 'ЛИРА|#32770'})
            throw "Фоновый запуск не завершён. $($_.Exception.Message) $($windows -join ' ') $job"
        }
        if(![IO.File]::Exists("$job.out")){throw "Нет ответа фонового процесса, код $exitCode. $job"}
        $result=[IO.File]::ReadAllText("$job.out")|ConvertFrom-Json -AsHashtable -Depth 80
        $wait=[Diagnostics.Stopwatch]::StartNew()
        do {
            $after=Get-Session24
            $closed=(!$result.process -or $result.process -notin $after.processes)
            if($closed){break}
            Start-Sleep -Milliseconds 180
        }while($wait.Elapsed.TotalSeconds -lt 8)
        if($exitCode -or $result.error){throw "Фоновая ЛИРА. $($result.error) $($result.location) $job"}
        if(!$closed){throw "Сеанс ЛИРЫ ещё не завершился. Не запускайте дубликат. $job"}
        $reply=$result.reply
        $reply.session=[ordered]@{mode='Quiet';isolated=$true;closed=$closed;process=$result.process;requests=$count}
        ConvertTo-Json -InputObject $reply -Depth 70 -Compress
        # Не оставляем копии модели в служебных файлах успешно завершённых запросов.
        foreach($f in $job,"$job.out"){
            try{Remove-Item -LiteralPath $f -ErrorAction Stop}catch{Write-Warning "Не удалось удалить временный файл $f"}
        }
    }finally{
        if($desk){$desk.Dispose()}
        if($acquired){$hostGuard.ReleaseMutex()}
        $hostGuard.Dispose()
    }
}
