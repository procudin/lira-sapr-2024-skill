"""Восстановление редактируемого плана статических нагрузок ЛИРА-САПР 2024."""
from __future__ import annotations

import hashlib
import json
import math
import re
import sys
from collections import Counter
from decimal import Decimal
from pathlib import Path

from loadplan import DIR, KINDS, LABELS, fields, fmt, integer, num, parse, require, unique, validate

AXES = {number: name for name, number in DIR.items()}
BY_LABEL = {"".join(value.split()): key for key, value in LABELS.items()}
FIXED = ("Собственный вес, если он присутствует, выгружен как фиксированные числовые нагрузки. "
         "При изменении геометрии, сечений или плотности пересчитайте их отдельно. Не добавляйте вес повторно.")
MAX_BYTES = 128 * 1024**2


def reject(value):
    raise ValueError(f"Недопустимое число JSON {value}.")


def decode(data):
    return json.loads(data, object_pairs_hook=unique, parse_constant=reject)


def load(path):
    require(path.is_file() and path.stat().st_size <= MAX_BYTES, f"Нужен файл до 128 МиБ. Проверьте {path}.")
    data = path.read_bytes()
    obj = decode(data.decode('utf-8-sig'))
    require(isinstance(obj, dict), f"Ожидался объект в {path.name}.")
    return obj, hashlib.sha256(data).hexdigest()


def index(rows, size, table):
    require(isinstance(rows, list) and rows, f"Нет строк таблицы {table}.")
    result = {}
    for row in rows:
        require(isinstance(row, list) and len(row) == size, f"Структура строки {table} неверна.")
        key = integer(row[0], table)
        require(key not in result, f"Повтор номера {key} в {table}.")
        result[key] = row
    return result


def geometry(model):
    label = model.get('systemLabel', model.get('system'))
    require(type(label) is int and label in (2, 3, 5), "Поддерживаются только статические схемы 2, 3 и 5.")
    require(model.get('system',label)==label, "Признаки схемы system и systemLabel различаются.")
    units = model.get("units", {})
    require(isinstance(units, dict) and units.get('geometry', 0) == 0, "Координаты схемы должны быть в метрах.")
    nodes = {key: [num(v, f"Координаты узла {key}") for v in row[1:]]
             for key,row in index(model.get('nodes'),4,'nodes').items()}
    bars = {}
    kind, width = (11,4) if label == 3 else (10,2)
    for eid,(_,code,text) in index(model.get('elements'),3,'elements').items():
        require(type(code) is int and code == kind and isinstance(text, str), f"Для схемы {label} нужен КЭ {kind}.")
        ids = [p.strip() for p in text.split(',')]
        require(len(ids)==width and all(re.fullmatch(r"[1-9]\d{0,9}", p) for p in ids),
                f"Проверьте список узлов КЭ {eid}.")
        ends = list(map(int,ids))
        require(len(set(ends)) == width and all(n in nodes for n in ends), f"Проверьте узлы КЭ {eid}.")
        bars[eid] = [code,*ends]
    return nodes, bars, label


def match_pair(model, raw, model_hash, raw_hash):
    fields(raw, ['names','loads','units','length','rsuRows','rsn'],
           ['textFile','sha256','sourceSha256','modelSha256','systemLabel','loadValues','title','version'])
    require(raw['units']=='tf' and raw['length']=='m', "Ожидаются исходные единицы tf и m.")
    for key in ('title','systemLabel','version','loadValues'):
        if key in model and key in raw:
            require(model[key] == raw[key], f"Входные файлы расходятся по полю {key}.")
    for data in (model,raw):
        if 'version' in data:
            require(str(data['version']).split('.')[0]=='2024', "Требуется выгрузка ЛИРА-САПР 2024.")
    for mode in [d[key] for d in (model,raw) for key in ('mode','loadValues') if key in d]:
        require(type(mode) is int and mode == 0, "Поддерживаются только расчётные значения нагрузок.")
    origin = [d[k] for d in (model,raw) for k in ('sha256','sourceSha256') if k in d]
    require(all(isinstance(v,str) and re.fullmatch('[a-fA-F0-9]{64}',v) for v in origin), "Неверная запись SHA-256.")
    require(len({h.lower() for h in origin}) <= 1, "Разные SHA-256 исходных моделей.")
    if 'readbackSha256' in model:
        require(str(model['readbackSha256']).lower()==raw_hash, "Прочитан другой файл readback.json.")
    if 'modelSha256' in raw:
        require(str(raw['modelSha256']).lower()==model_hash, "Прочитан другой файл model.json.")
    if 'rsn' in model:
        require(model['rsn']==raw['rsn'], "Матрица РСН в model.json и readback.json различается.")
    return ('readbackSha256' in model or 'modelSha256' in raw or
            all('sha256' in d or 'sourceSha256' in d for d in (model, raw)))


def cases_and_rsu(model, raw):
    cases = index(model.get('cases'),5,'cases')
    names = raw['names']
    rows = raw['rsuRows']
    require(isinstance(names,dict) and set(names) == {str(i) for i in range(1,len(cases)+1)}
            and set(cases) == set(range(1,len(cases)+1)), "Различаются номера или количество загружений.")
    require(isinstance(rows,list) and len(rows) in (0,len(cases)), "Неполная таблица РСУ.")
    result, settings = [], []
    for i in range(1, len(cases)+1):
        _, title, task, category, extra = cases[i]
        require(isinstance(title,str) and isinstance(names[str(i)],str)
                and title.casefold()==names[str(i)].casefold(), f"Различаются имена загружения {i}.")
        require(extra in ('',None), f"Дополнительные параметры загружения {i} не поддержаны.")
        require(task in ('',None,'1. Основная задача: C1. Основная задача; D1. Основная задача'),
                f"У загружения {i} неподдерживаемая привязка к задаче.")
        result.append(dict(id=i, name=title, loads=[]))
        if not rows:
            require(category in ('',None), f"В таблице 25 задан вид загружения {i}, но документа 8 с РСУ нет.")
            continue
        row = rows[i-1]
        require(isinstance(row,list) and len(row)==14, f"Ожидаются 14 полей РСУ в строке {i}.")
        for value in row:
            num(value, f"РСУ {i}")
        require(all(row[k]==0 for k in (1,4,5,6)), f"Дополнительные параметры РСУ {i} нельзя перенести без потерь.")
        kind = BY_LABEL.get(''.join(str(category).split()))
        require(kind in KINDS and KINDS[kind]==row[0], f"Не совпадают код и вид РСУ {i} ({category!r}).")
        require(row[2] in (0,1) and row[3] in range(10), f"Неподдерживаемый знак или группа РСУ {i}.")
        settings.append(dict(case=i,kind=kind,sign=int(row[2]),group=int(row[3]),
                             gamma=row[7],long=row[8],factors=row[9:]))
    return result, settings


def convert(value, units):
    if units == 'tf':
        return value
    return float(Decimal(str(value))*Decimal('9.80665'))


def one_load(r, system, units):
    fields(r, ['target','code','direction','case','values'])
    typ = integer(r['code'],'Код',0)
    axis = AXES[integer(r['direction'],'Направление',1,6)]
    vals = r['values']
    require(isinstance(vals,list) and len(vals)==(2 if typ==0 else 4), "Неизвестный формат величин нагрузки.")
    for x in vals:
        num(x,'Нагрузка')
    mapping = ({0:'node', 15:'platePoint', 16:'pressure'} if system==3 else
               {0:'node', 5:'point', 6:'uniform', 7:'trapezoid', 15:'point', 16:'uniform', 17:'trapezoid'})
    require(typ in mapping, f"Неподдерживаемый код нагрузки {typ} для схемы {system}.")
    kind = mapping[typ]
    load = dict(kind=kind, targets=[], axis=axis, value=convert(vals[0],units))
    if typ in (5,6,7):
        load['system']='local'
    if kind=='trapezoid':
        load.update(at=vals[1], end=vals[3], endValue=convert(vals[2],units))
    elif kind=='platePoint':
        load.update(x=vals[1],y=vals[2])
        require(vals[3]==0, "Дополнительная привязка сосредоточенной нагрузки плиты.")
    elif kind=='point':
        load['at'] = vals[1]
        require(vals[2:]==[0,0], "Дополнительные параметры силы на стержне.")
    else:
        require(not any(vals[1:]), f"Неподдерживаемые параметры нагрузки {kind}.")
    return load


def grouped(cases, raw, system, units):
    records, groups, multiplicity = [], {}, Counter()
    require(isinstance(raw['loads'],list) and raw['loads'], "Не найдены исходные статические нагрузки.")
    for line,r in enumerate(raw['loads'],1):
        try:
            load = one_load(r, system, units)
            target = integer(r['target'],'Цель')
            case = integer(r['case'],'Загружение',1,len(cases))
        except ValueError as exc:
            raise ValueError(f"Нагрузка {line}. {exc}") from exc
        record = [target,r['code'],r['direction'],case,r['values']]
        records.append(record)
        key = (case,r['code'],r['direction'],tuple(r['values']))
        # Номер повтора является частью ключа. Одна цель входит в каждую группу ровно один раз.
        j = multiplicity[key,target]
        multiplicity[key,target] += 1
        if (key,j) not in groups:
            groups[key,j] = load
            cases[case-1]['loads'].append(load)
        groups[key,j]['targets'].append(target)
    return records


def verify_rows(before, after):
    require(len(before)==len(after), "После повторного разбора изменилось количество воздействий.")
    def ordered(seq):
        return sorted((*row[:4],*row[4]) for row in seq)
    for i,(a,b) in enumerate(zip(ordered(before),ordered(after)),1):
        require(a[:4]==b[:4] and len(a)==len(b) and all(
            math.isclose(x,y,rel_tol=3e-15,abs_tol=0.0) and x==float(fmt(y))
            for x,y in zip(a[4:],b[4:])), f"Не воспроизведены значения исходной нагрузки в тс, строка {i}.")


def verify_native(path, geom, raw, sources):
    require(path.is_file() and path.stat().st_size <= MAX_BYTES, f"Недопустимый размер {path.name}.")
    blocks,names,loads,rsu = parse(path)
    unsupported = set(blocks)-set(range(9))-{17,-13}
    require(not unsupported, f"При импорте возможна потеря документов {sorted(unsupported)}.")
    nodes, bars, label = geom
    header = {}
    for line in blocks[0].split('/'):
        key, sep, body = line.partition(';')
        if sep and key.strip() in ('2','8','33','39'):
            key = key.strip()
            require(key not in header, f"Повтор поля {key} документа 0 в {path.name}.")
            header[key] = body.strip()
    require(header.get('2')==str(label), f"Разные признаки схемы у {path.name} и model.json.")
    require(header.get('8','0')==('1' if rsu else '0'), f"Неподдерживаемый признак РСУ в {path.name}.")
    rows = [s for s in header.get('39','').split(';') if s.strip()]
    require(len(rows)==len(names), f"Повтор или ошибка в загружениях документа 0 в {path.name}.")
    require({str(k):v.casefold() for k,v in names.items()}=={k:v.casefold() for k,v in raw['names'].items()},
            f"В {path.name} другой состав загружений.")
    require(rsu==raw['rsuRows'], f"В {path.name} другие строки РСУ.")
    used = {int(row.split()[3]) for row in blocks.get(6,'').split('/') if row.strip()}
    known = {int(row.split()[0]) for row in blocks.get(7,'').split('/') if row.strip()}
    require(known == used, f"Неиспользуемые величины нагрузок в документе 7 в {path.name}.")
    verify_rows(sources,loads)
    pts = [list(map(float,row.split())) for row in blocks[4].split('/') if row.strip()]
    require(len(pts)==len(nodes), f"Количество узлов в {path.name} отличается.")
    for i,p in enumerate(pts,1):
        require(i in nodes and len(p)==3 and all(math.isclose(a,b,abs_tol=5.1e-6,rel_tol=1e-12)
                for a,b in zip(p,nodes[i])), f"Отличаются координаты узла {i} в {path.name}.")
    elems = [list(map(int,row.split())) for row in blocks[1].split('/') if row.strip()]
    require(len(elems)==len(bars) and all([e[0],*e[2:]]==bars.get(i) for i,e in enumerate(elems,1)),
            f"Другая топология в {path.name}.")


def export(folder, dest, units='tf'):
    require(units in ('tf','kN'), "Допустимы единицы tf или kN.")
    require(dest.suffix.lower()=='.json' and not dest.exists(), "Нужен новый выходной файл .json.")
    model,model_hash = load(folder/'model.json')
    raw,raw_hash = load(folder/'readback.json')
    linked = match_pair(model, raw, model_hash, raw_hash)
    geom = geometry(model)
    cases, settings = cases_and_rsu(model,raw)
    sources = grouped(cases,raw,geom[2],units)
    plan = dict(mode='replace', units=units, cases=cases)
    if settings:
        plan['rsu']=settings
    require(isinstance(raw['rsn'],list), "Нет полной матрицы РСН.")
    if raw['rsn']:
        plan['rsn']=raw['rsn']
    native = []
    for name in ('input.txt','source.txt'):
        if (folder/name).exists():
            verify_native(folder/name,geom,raw,sources)
            native.append(name)
    text = json.dumps(plan, ensure_ascii=False, allow_nan=False, indent=2)+'\n'
    decoded = decode(text)
    restored,rows = validate(decoded,geom)
    verify_rows(sources,restored)
    require(rows==raw['rsuRows'] and decoded.get('rsn',[])==raw['rsn'], "После сборки изменились параметры РСУ или РСН.")
    require(len(decoded['cases'])==len(cases), "Изменилось количество загружений.")
    warnings = [FIXED]
    if not native:
        warnings.append("Нет source.txt или input.txt для проверки исходных документов схемы.")
    if not linked:
        warnings.append("Нет общей контрольной суммы пары файлов. Используйте данные из одной выгрузки.")
    if not any(k in d for k in ('loadValues','mode') for d in (model,raw)):
        warnings.append("В архивной выгрузке отсутствует loadValues. Проверьте, что загружения расчётные.")
    data = text.encode("utf-8")
    dest.parent.mkdir(parents=True,exist_ok=True)
    with dest.open('xb') as f:
        f.write(data)
    require(dest.read_bytes()==data, "Изменилось содержимое файла после записи.")
    return dict(status="ok",file=str(dest.resolve()),verified=True,mode="replace",units=units,
                systemLabel=geom[2],caseCount=len(cases),loadCount=len(sources),
                groupedLoadCount=sum(len(c['loads']) for c in cases),rsuCount=len(rows),
                rsnCount=len(raw['rsn']),fixedLoads=True,hashLinked=linked,
                checkedText=native,warnings=warnings)


def main(args):
    try:
        require(len(args)==2 or (len(args)==4 and args[2]=='--units'),
                "Вызов export_plan.py <каталог> <новый файл.json> [--units tf|kN]")
        result = export(Path(args[0]),Path(args[1]),args[3] if len(args)==4 else 'tf')
    except (ValueError,OSError,KeyError,IndexError,TypeError,ArithmeticError,RecursionError) as exc:
        result = dict(status='error',error=str(exc))
    print(json.dumps(result,ensure_ascii=True,allow_nan=False))
    return 0 if result['status']=='ok' else 1


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
