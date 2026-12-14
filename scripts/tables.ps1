# Преобразования строк и работа с временными таблицами ILiraDocument.
$LiraKinds = [ordered]@{nodes=2; elements=3; restraints=4; stiffnesses=9; assignments=10; cases=25}
$LiraBarKinds = [ordered]@{hinges=15; angles=17; designSections=22}
$LiraWidths = @{nodes=4; elements=3; restraints=8; stiffnesses=9; assignments=2}

function ConvertTo-LiraCell($Value) {
    if ($null -eq $Value) { return '' }
    if ($Value -is [array] -or $Value -is [Collections.IDictionary] -or $Value -is [bool]) {
        throw 'Ячейка должна содержать число, строку или null.'
    }
    $s = [Convert]::ToString($Value,[cultureinfo]::InvariantCulture)
    if ($s -match '[\t\r\n\x00]') { throw 'Переносы строк, NUL и табуляция в ячейках запрещены.' }
    return $s
}


# Для шарниров удобнее явно назвать степени свободы на обоих концах.
function Convert-BarOptions($Plan,[int]$SystemLabel,[object[]]$Elements) {
    $out=[ordered]@{}
    $types=@{}
    foreach($e in $Elements){$types[[int]$e[0]]=[int]$e[1]}
    foreach($field in 'angles','hinges','designSections'){
        if(!$Plan.Contains($field)){continue}
        if ($SystemLabel -and $SystemLabel -notin 2,5) {throw "Поле $field предназначено для рам с признаком 2 или 5."}
        if ($field -eq 'angles' -and $SystemLabel -eq 2) {throw 'Для поворота осей стержня нужен признак 5.'}
        $data=$Plan[$field]
        if ($data -isnot [array] -or !$data.Count){throw "$field должен быть непустым массивом строк."}
        $rows=[Collections.Generic.List[object]]::new()
        $seen=@{}
        $width=if($field -eq 'hinges'){3}else{2}
        foreach($row in $data){
            if ($row -isnot [array] -or $row.Count -ne $width -or $row[0] -isnot [ValueType] -or [string]$row[0] -notmatch '^[1-9][0-9]*$'){
                throw "Некорректная строка $field. Нужны номер стержня и параметры."
            }
            $n=[int]$row[0]
            if($seen.ContainsKey($n) -or ($types.Count -and $types[$n] -ne 10)){throw "В $field повтор номера либо отсутствует КЭ 10 с номером $n."}
            $seen[$n]=$true
            if ($field -eq 'hinges') {
                $values=[object[]]::new(15)
                $values[0]=$n
                $axes=@('X','Y','Z','MX','MY','MZ')
                for($end=1;$end -le 2;$end++){
                    if ($row[$end] -isnot [array]){throw 'Укажите массивы освобождений в начале и конце стержня.'}
                    foreach($dir in $row[$end]){
                        if ($dir -isnot [string] -or $dir -cnotin $axes -or ($SystemLabel -eq 2 -and $dir -cnotin 'X','Z','MY')){throw "Неизвестный или недопустимый шарнир $dir для КЭ $n."}
                        $col=1+7*($end-1)+[array]::IndexOf($axes,$dir)
                        if ($null -ne $values[$col]){throw "Повтор шарнира $dir, КЭ $n."}
                        $values[$col]=0
                    }
                }
                $rows.Add($values)
            } elseif ($field -eq 'designSections'){
                if ($row[1] -isnot [ValueType] -or [string]$row[1] -notmatch '^[1-9][0-9]*$' -or [int]$row[1] -lt 2){throw 'Нужно целое число расчётных сечений от 2.'}
                $rows.Add(@($n,[int]$row[1]))
            } else {
                if ($row[1] -isnot [ValueType] -or $row[1] -is [bool] -or ![double]::IsFinite([double]$row[1]) -or [math]::Abs([double]$row[1]) -gt 360){throw 'Проверьте угол в градусах.'}
                $rows.Add(@($n,[double]$row[1]))
            }
        }
        $out[$field]=$rows.ToArray()
    }
    return $out
}

function Get-LiraTableId([string]$Key) {
    if($Key -match '^table([0-9]+)$'){return [int]$Matches[1]}
    if($LiraBarKinds.Contains($Key)){return $LiraBarKinds[$Key]}
    return $LiraKinds[$Key]
}

function Read-LiraSpec([string]$File, [bool]$New) {
    $raw=Get-Content -LiteralPath $File -Raw -Encoding utf8
    $parsed=[Text.Json.JsonDocument]::Parse([string]$raw,[Text.Json.JsonDocumentOptions]::new())
    try {
        if ($parsed.RootElement.ValueKind -ne [Text.Json.JsonValueKind]::Object) { throw 'Нужен объект JSON.' }
        $keys=@{}
        foreach ($prop in $parsed.RootElement.EnumerateObject()) {
            if ($keys.ContainsKey($prop.Name)) {throw "Повтор поля JSON $($prop.Name)."}
            $keys[$prop.Name]=$true
        }
    } finally { $parsed.Dispose() }
    $spec = $raw | ConvertFrom-Json -AsHashtable
    if ($spec -isnot [Collections.IDictionary] -or !$spec.Count) { throw 'Ожидается непустой объект JSON.' }
    $allowed = @('nodes','elements','restraints','assignments','angles','hinges','designSections')
    if ($New) {
        $allowed += 'systemLabel','description','loadValues','selfWeight','stiffnesses'
        if (!$spec.Contains('nodes') -or !$spec.Contains('elements') -or !$spec.Contains('systemLabel')) {
            throw 'Новая схема требует systemLabel, nodes и elements.'
        }
        if ([string]$spec.systemLabel -notin '1','2','3','4','5','6','15') { throw 'Неверный признак схемы.' }
        if ($spec.Contains('loadValues') -and [string]$spec.loadValues -notin '0','1') { throw 'loadValues должен быть 0 или 1.' }
        if ($spec.Contains('description') -and ([string]$spec.description).Length -gt 255) { throw 'Слишком длинное описание.' }
        if ($spec.Contains('selfWeight')) {
            if ($spec.selfWeight -isnot [int] -and $spec.selfWeight -isnot [long] -and $spec.selfWeight -isnot [double] -and $spec.selfWeight -isnot [decimal] -and $spec.selfWeight -isnot [single]) {
                throw 'selfWeight должен быть числом JSON без кавычек, с десятичной точкой.'
            }
            $factor = [single]$spec.selfWeight
            if ($factor -le 0 -or ![single]::IsFinite($factor) -or !$spec.Contains('assignments') -or !$spec.Contains('stiffnesses')) {
                throw 'Собственный вес требует положительного коэффициента, жёсткостей и назначений.'
            }
        }
    }
    foreach ($key in $spec.Keys) {
        if ($key -cnotin $allowed) { throw "Неподдерживаемое поле $key для данной операции." }
        if (!$LiraWidths.ContainsKey($key)) { continue }
        $rows = $spec[$key]
        if ($rows -isnot [array] -or $rows.Count -eq 0) { throw "$key должен быть непустым массивом строк." }
        $seen = @{}
        foreach ($row in $rows) {
            if ($row -isnot [array] -or $row.Count -ne $LiraWidths[$key]) { throw "Неверная ширина строки в $key. Требуется $($LiraWidths[$key])." }
            foreach ($v in $row) { $null = ConvertTo-LiraCell $v }
            if ([string]$row[0] -notmatch '^[1-9]\d*$' -or $seen.ContainsKey([int]$row[0])) { throw "Ошибка номера или дубликат в $key." }
            $seen[[int]$row[0]] = $true
            if ($New -and $key -in 'nodes','elements','stiffnesses' -and [int]$row[0] -ne $seen.Count) { throw "При создании $key нумеруется от 1 без пропусков." }
            switch ($key) {
                nodes {
                    foreach ($v in $row[1..3]) {
                        $n = 0.0
                        if (![double]::TryParse((ConvertTo-LiraCell $v),[Globalization.NumberStyles]::Float,[cultureinfo]::InvariantCulture,[ref]$n) -or ![double]::IsFinite($n)) {
                            throw 'Ожидаются конечные координаты X, Y, Z с десятичной точкой.'
                        }
                    }
                }
                elements {
                    if ([string]$row[1] -notmatch '^[1-9]\d*$' -or [string]$row[2] -notmatch '^\s*[1-9]\d*(\s*,\s*[1-9]\d*)*\s*$') { throw 'Проверьте тип КЭ и перечень узлов через запятую.' }
                    $ids = @(([string]$row[2] -split ',') | ForEach-Object {[int]$_})
                    if ([int]$row[1] -eq 10 -and ($ids.Count -ne 2 -or $ids[0] -eq $ids[1])) { throw 'Для КЭ 10 укажите два разных узла.' }
                    if ([int]$row[1] -eq 11 -and ($ids.Count -ne 4 -or ($ids | Sort-Object -Unique).Count -ne 4)) { throw 'Для КЭ 11 требуются четыре разных узла.' }
                    if ($New -and ($ids | Where-Object {$_ -gt $spec.nodes.Count})) { throw 'В элементе указан отсутствующий узел.' }
                }
                restraints {
                    if ($New -and [int]$row[0] -gt $spec.nodes.Count) { throw 'Связи указаны для отсутствующего узла.' }
                    foreach ($v in $row[1..7]) { if ([string]$v -notin '','1') { throw 'Для связи укажите 1, для свободной степени — null.' } }
                }
                assignments {
                    if ([string]$row[1] -notmatch '^[1-9]\d*$' -or ($New -and ([int]$row[0] -gt $spec.elements.Count -or !$spec.Contains('stiffnesses') -or [int]$row[1] -gt $spec.stiffnesses.Count))) {
                        throw 'Проверьте номер элемента и номер жёсткости.'
                    }
                }
            }
        }
    }
    if ($New -and $spec.Contains('selfWeight') -and $spec.assignments.Count -ne $spec.elements.Count) {
        throw 'Для задания собственного веса назначьте жёсткости всем элементам.'
    }
    if ($New) {
        $null=Convert-BarOptions $spec ([int]$spec.systemLabel) $spec.elements
    }else{
        $null=Convert-BarOptions $spec 0 @()
    }
    return $spec
}

function Invoke-LiraTable($Document, [int]$Kind, [object[]]$Rows) {
    $list = $Document.AllTables
    $idx = $list.ItemCount
    $name = 'com24_' + [guid]::NewGuid().ToString('N').Substring(0,10)
    if($live){$cache24.created++}
    $table = $list.CreateNewItem($Kind,$null,0,$name,-1)
    if ($null -eq $table) { throw "Недоступна таблица $Kind." }
    try {
        if ($PSBoundParameters.ContainsKey('Rows')) {
            if (!$Rows.Count) { throw 'Пустая замена таблицы запрещена.' }
            $lines = foreach ($row in $Rows) {
                $cells = foreach ($v in $row) { ConvertTo-LiraCell $v }
                $cells -join [char]9
            }
            $table.SetContents(($lines -join "`r`n"))
            $errText = ''
            if (!$table.Apply([ref]$errText)) { throw "ЛИРА отклонила таблицу $Kind. $errText" }
            $table.RefillFromModel()
        }
        [object]$matrix = $null
        $table.GetContents([ref]$matrix)
        $result = [Collections.Generic.List[object]]::new()
        if ($null -ne $matrix -and $matrix.Length) {
            if ($matrix.Rank -ne 2) { throw "Ожидалась матрица для таблицы $Kind." }
            for ($r=$matrix.GetLowerBound(0); $r -le $matrix.GetUpperBound(0); $r++) {
                $row = [object[]]::new($matrix.GetLength(1))
                for ($c=$matrix.GetLowerBound(1); $c -le $matrix.GetUpperBound(1); $c++) {
                    $row[$c-$matrix.GetLowerBound(1)] = $matrix[$r,$c]
                }
                $result.Add($row)
            }
        }
        return ,$result.ToArray()
    } finally {
        if ($list.ItemCount -gt $idx -and $list.Item($idx).Name -eq $name) { $list.Delete($idx) }
        else { throw 'Состав таблиц изменился извне. Операция прервана.' }
    }
}

function Merge-LiraRows([object[]]$Base, [object[]]$Changes, [string]$Key) {
    $index = @{}
    for ($i=0; $i -lt $Base.Length; $i++) {
        $n = [int]$Base[$i][0]
        if ($index.ContainsKey($n)) { throw "Повтор номера $n в $Key." }
        $index[$n] = $i
    }
    $merged = $Base.Clone()
    foreach ($row in $Changes) {
        $n = [int]$row[0]
        if (!$index.ContainsKey($n)) { throw "В $Key отсутствует строка $n. Запись отменена." }
        $merged[$index[$n]] = $row
    }
    return ,$merged
}

function Assert-LiraRows([object[]]$Expected,[object[]]$Actual,[string]$Key) {
    if ($Expected.Count -ne $Actual.Count) { throw "Не совпало число строк в $Key." }
    for ($r=0; $r -lt $Expected.Count; $r++) {
        if ($Expected[$r].Length -ne $Actual[$r].Length) { throw "Не совпало число столбцов в $Key." }
        for ($c=0; $c -lt $Expected[$r].Length; $c++) {
            $x = ConvertTo-LiraCell $Expected[$r][$c]
            $y = ConvertTo-LiraCell $Actual[$r][$c]
            if ($Key -in 'nodes','angles','table17' -and $c -gt 0) {
                if ($y.Length -and [math]::Abs([double]$x - [double]$y) -le 1e-8) { continue }
            } elseif ($Key -eq 'elements' -and $c -eq 2) {
                if (($x -replace '\s','') -eq ($y -replace '\s','')) { continue }
            } elseif ($x.Trim() -ceq $y.Trim()) { continue }
            throw "Несовпадение $Key, строка $($r+1), столбец $($c+1). Ожидалось «$x», получено «$y»."
        }
    }
}

function Get-LiraSnapshot($Doc,[int[]]$Ids,[bool]$Optional=$false) {
    $data=[ordered]@{}
    foreach ($kind in $Ids) {
        $key = $LiraKinds.Keys | Where-Object {$LiraKinds[$_] -eq $kind} | Select-Object -First 1
        if ($kind -eq 24) { $key='rsn' }
        if (!$key) { $key="table$kind" }
        try {
            # Только снимки чистой вкладки из этой задачи. Не сохраняем произвольные
            # таблицы, которые зависят от текущего вида, загружения или выделения.
            $stable=$live -and $kind -in 2,3,4,9,10,14,15,17,22,24,25,28
            if($stable -and $Refresh){$cache24.tables.Remove($key)}
            if($stable -and !$Refresh -and $cache24.tables.Contains($key)){
                $cache24.reused++
                $data[$key]=$cache24.tables[$key]
            }else{
                if ($kind -eq 24) { $data[$key]=Invoke-LiraDcl $Doc }
                else { $data[$key] = Invoke-LiraTable $Doc $kind }
                if($stable){$cache24.tables[$key]=$data[$key]}
            }
        }
        catch {
            if (!$Optional) { throw }
            $notes.Add("Таблица $kind недоступна или пуста. $($_.Exception.Message)")
            $data[$key]=$null
        }
    }
    return $data
}

function Get-LiraEdit24($Document,$Patch) {
    # Все ссылки и строки проверяем до первого Apply, включая последнюю таблицу патча.
    $existing=Get-LiraSnapshot $Document @(2,3,4,10)
    if($Patch.Contains('elements')){
        $known=@($existing.nodes|ForEach-Object {[int]$_[0]})
        foreach($row in $Patch.elements){
            foreach($id in ($row[2] -split ',')){if([int]$id -notin $known){throw "Отсутствует узел $id."}}
        }
    }
    $effective=$existing.elements
    if($Patch.Contains('elements')){$effective=Merge-LiraRows $existing.elements $Patch.elements 'elements'}
    $options=Convert-BarOptions $Patch ([int]$Document.SystemLabel) $effective
    if($Patch.Contains('assignments')){
        $stiffness=@((Invoke-LiraTable $Document 9)| ForEach-Object {[int]$_[0]})
        foreach($row in $Patch.assignments){
            if([int]$row[1] -notin $stiffness){throw "Нет жёсткости $($row[1])."}
        }
    }
    $pending=[ordered]@{}
    foreach($key in 'nodes','elements','assignments','restraints','angles','hinges','designSections'){
        if(!$Patch.Contains($key)){continue}
        if($key -eq 'elements'){$pending.elements=$effective; continue}
        if($options.Contains($key)){
            $base=Invoke-LiraTable $Document (Get-LiraTableId $key)
            $rows=$options[$key]
        }else{
            $base=$existing[$key]
            $rows=$Patch[$key]
        }
        $pending[$key]=Merge-LiraRows $base $rows $key
    }
    if($pending.Contains('nodes') -or $pending.Contains('elements')){
        $byId=@{}
        $nodes=if($pending.Contains('nodes')){$pending.nodes}else{$existing.nodes}
        foreach($node in $nodes){$byId[[int]$node[0]]=$node}
        foreach($bar in $effective){
            if([int]$bar[1] -ne 10){continue}
            $a,$b=@($bar[2] -split ','|ForEach-Object {$byId[[int]$_][0]})
            if(!$a -or !$b){throw "Проверьте связь узлов стержня $($bar[0])."}
            $u=$byId[[int]$a]; $v=$byId[[int]$b]
            if([double]$u[1] -eq [double]$v[1] -and [double]$u[2] -eq [double]$v[2] -and [double]$u[3] -eq [double]$v[3]){
                throw "Стержень $($bar[0]) получил нулевую длину."
            }
        }
    }
    return @{existing=$existing;pending=$pending}
}
