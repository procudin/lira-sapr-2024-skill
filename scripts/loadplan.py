"""Статические загружения ЛИРА-САПР 2024. Обмен текстом только через локальные файлы."""
import json
import math
from pathlib import Path
import re
import sys

KINDS = {"P":0, "Pl1":1, "Pl":1, "Pt1":2, "Pt2":2, "Pt":2}
LABELS={"P":"Постоянное ( P)", "Pl1":"Длит. доминир.1 ( Pl1)", "Pl":"Длит. прочие ( Pl)",
        "Pt1":"Кратк. доминир.1 ( Pt1)", "Pt2":"Кратк. доминир.2 ( Pt2)", "Pt":"Кратк. прочие ( Pt)"}
DIR = {"X":1, "Y":2, "Z":3, "MX":4, "MY":5, "MZ":6}
TYPES = {"node":0, "point":15, "uniform":16, "trapezoid":17, "pressure":16, "platePoint":15}
def require(test, text):
    if not test:
        raise ValueError(text)

def unique(items):
    d={}
    for k,v in items:
        require(k not in d, f"Дубликат ключа {k}")
        d[k]=v
    return d

def read(path):
    return json.loads(Path(path).read_text(encoding="utf-8-sig"), object_pairs_hook=unique)

def fields(o, mandatory, opt=()):
    require(isinstance(o,dict), "Ожидается объект JSON")
    bad=set(o)-set(mandatory)-set(opt)
    missing=set(mandatory)-set(o)
    require(not bad and not missing, f"Лишние ключи {sorted(bad)}, отсутствуют {sorted(missing)}")

def num(x, tag, lo=-1e10, hi=1e10):
    require(type(x) in (float,int) and math.isfinite(x) and lo<=x<=hi, f"{tag} вне диапазона или не число JSON")
    return x

def integer(x, tag, lo=1, hi=2147483647):
    require(type(x) is int and lo<=x<=hi, f"{tag} должен быть целым числом от {lo} до {hi}")
    return x

def label(s):
    require(isinstance(s,str) and re.fullmatch(r"[а-яА-ЯёЁa-zA-Z0-9 _.,+\-×]{1,40}",s) and s.strip()==s and s, f"Недопустимое имя {s!r}")
    return s

def numbers(a, n, tag):
    require(isinstance(a,list) and len(a)==n, f"{tag} требует {n} значений")
    return [num(x,tag) for x in a]

def fmt(x):
    return format(x,".12g")

def rsu_row(item, i):
    fields(item,["case","kind","gamma","long","factors"],["sign","group"])
    require(integer(item["case"],"case")==i and item["kind"] in KINDS, f"Проверьте порядок и вид РСУ {i}")
    sign=integer(item.get("sign",0),"sign",0,1)
    group=integer(item.get("group",0),"group",0,9)
    row=[KINDS[item["kind"]],0,sign,group,0,0,0,num(item["gamma"],"gamma",0.01,99),num(item["long"],"long",0,1)]
    row+=numbers(item["factors"],5,"Коэффициенты РСУ")
    require(all(0<=x<=99 and abs(x-round(x,2))<1e-10 for x in row[7:]),"РСУ требуют неотрицательных чисел с точностью до 0.01")
    return row

def load_records(load, case, scale, geom=None):
    require(isinstance(load,dict),"Нагрузка должна быть объектом JSON")
    k=load.get("kind")
    require(k in TYPES, f"Не поддерживается вид нагрузки {k}")
    extra={"point":["at"],"trapezoid":["at","end","endValue"],"platePoint":["x","y"]}.get(k,[])
    fields(load, ["kind","targets","axis","value"]+extra, ["system"])
    axis=load["axis"]
    require(axis in DIR, "Ось должна быть X, Y, Z, MX, MY или MZ")
    system=load.get("system","global")
    require(system in ("global","local") and (k!="node" or system=="global"), "Проверьте систему координат")
    if k in ("pressure", "platePoint"):
        require(axis=="Z" and system=="global","Для плиты используйте глобальную ось Z")
    code=TYPES[k]-(10 if system=="local" else 0)
    require(k!="trapezoid" or (axis in ("X","Y","Z") and not (system=="local" and axis=="X")), "Недоступное направление трапеции")
    value=num(load["value"],"value")/scale
    a=num(load.get("at",0),"at",0)
    b=num(load.get("end",0),"end",0)
    p2=num(load.get("endValue",0),"endValue")/scale
    if k=="platePoint":
        a,p2=num(load["x"],"x",0),num(load["y"],"y",0)
    require(value!=0 or (k=="trapezoid" and p2!=0), "Нулевая нагрузка")
    require(k!="trapezoid" or b>a,"Вторая привязка трапеции должна быть больше первой")
    targets=load["targets"]
    require(isinstance(targets,list) and targets and len(set(targets))==len(targets),"targets требует уникальных номеров")
    for t in targets:
        integer(t,"Номер цели")
        if geom:
            nodes,bars,system_id=geom
            if system_id==2:
                require(axis in ("X","Z","MY"),f"Направление {axis} вне плоскости XZ для схемы 2")
            if system_id==3:
                require(axis in ("Z","MX","MY"),f"Направление {axis} вне степеней свободы плиты")
            if k=="node":
                require(t in nodes,f"Нет узла {t}")
            elif k in ("pressure", "platePoint"):
                require(t in bars and bars[t][0]==11,f"Требуется элемент плиты КЭ 11 с номером {t}")
                if k=="platePoint":
                    _,i,j,h,w=bars[t]
                    x0,y0,z0=nodes[i]
                    x1,y1,z1=nodes[w]
                    require(x1>x0 and y1>y0 and z1==z0 and list(nodes[j])==[x1,y0,z0]
                            and list(nodes[h])==[x0,y1,z0],f"Нужен прямоугольник с локальными осями X и Y, КЭ {t}")
                    require(0<a<x1-x0 and 0<p2<y1-y0,f"Точка должна быть внутри КЭ {t}")
            else:
                require(t in bars and bars[t][0]==10, f"Для нагрузки требуется стержень КЭ 10 с номером {t}")
                length=math.dist(nodes[bars[t][1]],nodes[bars[t][2]])
                require(max(a,b)<=length+1e-9, f"Привязка вне длины стержня {t} ({length:g} м)")
        vals=[value,0] if k=="node" else [value,a,p2,b]
        yield [t,code,DIR[axis],case,vals]

def validate(plan, geom=None):
    fields(plan,["mode","units","cases"],["rsu","rsn"])
    require(plan["mode"] in ("extend","replace"), "Укажите mode extend или replace")
    require(plan["units"] in ("kN","tf"), "Укажите kN или tf")
    cases=plan["cases"]
    require(isinstance(cases,list) and cases,"Нет загружений")
    scale=9.80665 if plan["units"]=="kN" else 1
    loads=[]
    for i,case in enumerate(cases,1):
        fields(case,["id","name","loads"])
        require(integer(case["id"],"id")==i, "Нумеруйте загружения от 1 подряд")
        label(case["name"])
        require(isinstance(case["loads"],list),"loads должен быть массивом")
        if plan["mode"]=="replace":
            require(case["loads"],f"Пустое загружение {i} при замене")
        for load in case["loads"]:
            loads.extend(load_records(load,i,scale,geom))
    require(len({c["name"].casefold() for c in cases})==len(cases),"Повтор имени загружения")
    rsu=plan.get("rsu",[])
    require(isinstance(rsu,list) and ("rsu" not in plan or len(rsu)==len(cases)), "РСУ задаются для всех загружений")
    rows=[rsu_row(o,i) for i,o in enumerate(rsu,1)]
    rsn=plan.get("rsn",[])
    require(isinstance(rsn,list) and ("rsn" not in plan or rsn),"rsn должен быть непустым массивом")
    names=set()
    for col in rsn:
        fields(col,["name","factors"])
        name=label(col["name"]).casefold()
        require(name not in names,"Повтор имени РСН")
        names.add(name)
        factors=numbers(col["factors"],len(cases),col["name"])
        require(any(factors),"Сочетание из нулей")
        groups=[row[3] for row,f in zip(rows,factors) if f and row[3]]
        require(len(groups)==len(set(groups)),f"РСН {name} содержит взаимоисключающие загружения")
    return loads,rows

def document_blocks(text):
    """Отрицательный индекс отмечает фигурные скобки в приложении к документу жёсткостей."""
    parts=list(re.finditer(r"(?m)^[ \t]*\(\s*(\d+)\s*/",text))
    blocks={}
    require(parts and not text[:parts[0].start()].strip(), "Неизвестный заголовок исходного текста")
    for i,m in enumerate(parts):
        idx=int(m.group(1))
        require(idx not in blocks, f"Повторный документ {idx}")
        section=text[m.end():parts[i+1].start() if i+1<len(parts) else len(text)].strip()
        if idx==3 and not section.endswith(")"):
            extra=re.fullmatch(r"(?s)(.*?\))\s*(\{13\s*/[^{}]*\})",section)
            require(extra, "Неизвестные данные после документа 3")
            section,blocks[-13]=extra.groups()
        require(section.endswith(")") and not re.search(r"(?m)^[ \t]*[{]",section), f"Не завершён документ {idx}")
        blocks[idx]=section[:-1].strip()
    return blocks


def parse(path):
    blocks=document_blocks(Path(path).read_text(encoding="utf-8-sig"))
    require({0,1,3,4}<=blocks.keys(), "Неполная схема или неизвестная структура исходного текста")
    def rows(idx):
        return [r.split() for r in blocks.get(idx,"").split("/") if r.strip()]
    head=blocks[0]
    unit=re.search(r"(?:^|[\n/])\s*33\s*;([^/]+)",head)
    require(unit and re.fullmatch(r"M\s+1\s+CM\s+100\s+T\s+1\s+C\s+1",unit[1].strip()),"Нужны единицы текстовой схемы M 1 CM 100 T 1 C 1")
    names=re.search(r"(?:^|[\n/])\s*39\s*;([^/]+)",head)
    names={int(n):s.strip() for n,s in re.findall(r"(\d+)\s*:\s*([^;]*);",names[1])} if names else {}
    vals={}
    for row in rows(7):
        idx=int(row[0])
        require(idx not in vals,"Повтор кода величины нагрузки")
        vals[idx]=list(map(float,row[1:]))
    loads=[]
    for row in rows(6):
        require(len(row)==5, f"Неподдерживаемая строка документа 6 {row}")
        target,typ,axis,key,case=map(int,row)
        loads.append([target,typ,axis,case,vals[key]])
    return blocks, names, loads, [list(map(float,r)) for r in rows(8)]

def body(title,blocks,cases,loads,rsu):
    header=blocks[0]
    def header_field(key,value):
        nonlocal header
        pattern=rf"(?m)(^|(?<=/))\s*{key}\s*;[^/]*/"
        header=re.sub(pattern, "", header)
        if value is not None:
            header=header.rstrip()+f"\n{key}; {value}/\n"
    header_field(1,None)
    header=f"1; {title}/ "+header.lstrip()
    header_field(39,"\n"+"\n".join(f"{c['id']}: {c['name']} ;" for c in cases)+"\n")
    header_field(8,"1 " if rsu else None)
    blocks[0]=header
    for k in (6,7,8): blocks.pop(k,None)
    records,values=[],[]
    for i,(t,code,d,n,vals) in enumerate(loads,1):
        records.append(f"{t} {code} {d} {i} {n} /")
        values.append(f"{i} "+" ".join(map(fmt,vals))+" /")
    blocks[6]="\n".join(records)
    blocks[7]="\n".join(values)
    if rsu:
        blocks[8]="\n".join(" ".join(map(fmt,row))+" /" for row in rsu)
    profiles=blocks.pop(-13,"")
    return "\n".join(f"( {k}/\n{blocks[k]}\n )\n"+(profiles+"\n" if k==3 and profiles else "") for k in sorted(blocks))

def build(plan, source, snapshot, dest):
    snap=read(snapshot)
    require(snap["system"] in (2,3,5) and snap["mode"]==0,"Поддержаны статические схемы 2, 3 и 5 с расчётными значениями")
    nodes={int(row[0]):row[1:] for row in snap["nodes"]}
    bars={int(i):[int(kind),*map(int,str(connect).split(','))] for i,kind,connect in snap["elements"]}
    if snap["system"]==3:
        require(all(v[0]==11 and len(v)==5 for v in bars.values()),"Для плиты нужен КЭ 11")
    else:
        require(all(v[0]==10 and len(v)==3 for v in bars.values()),"Нужна линейная стержневая схема КЭ 10")
    changes,rsu=validate(plan,(nodes,bars,snap["system"]))
    blocks,names,old,prior=parse(source)
    unsupported=blocks.keys()-set(range(9))-{17,-13}
    require(not unsupported,f"Возможна потеря данных при импорте. Дополнительные документы {sorted(unsupported)}")
    if plan["mode"]=="extend":
        require(not names or max(names)<=len(plan["cases"]),"Укажите в плане все исходные загружения вместе с добавляемыми")
        require(not prior or rsu,"Для существующих РСУ задайте в плане полную таблицу rsu")
        loads=old+changes
    else:
        loads=changes
    require(all(row[1] in (0,5,6,7,15,16,17) for row in loads),"Есть неподдержанные типы нагрузок в исходнике")
    require({r[3] for r in loads}==set(range(1,len(plan["cases"])+1)), "Есть пустые или неописанные загружения")
    text=body(Path(dest).stem,blocks,plan["cases"],loads,rsu)
    with Path(dest).open("x",encoding="utf-8-sig",newline="\r\n") as f: f.write(text)

def compare(expected, received):
    b1,n1,l1,r1=parse(expected)
    b2,n2,l2,r2=parse(received)
    require({k:v.casefold() for k,v in n1.items()}=={k:v.casefold() for k,v in n2.items()},f"Изменились имена загружений {n2}")
    def strips(seq):
        return sorted(tuple(x[:4])+tuple(x[4]) for x in seq)
    for name,lhs,rhs in (("нагрузки",strips(l1),strips(l2)),("РСУ",r1,r2)):
        require(len(lhs)==len(rhs),f"Разное число строк ({name}) {len(lhs)} и {len(rhs)}")
        for i,(x,y) in enumerate(zip(lhs,rhs),1):
            require(len(x)==len(y) and all(math.isclose(a,b,abs_tol=1e-10,rel_tol=0.000006) for a,b in zip(x,y)),f"Изменились {name}, строка {i}. Ожидалось {x}, получено {y}")
    for idx in (1,2,3,4,5,17,-13):
        clean=lambda b: " ".join(b.get(idx,"").split()).replace(" /","/").replace("/ ","/")
        require(clean(b1)==clean(b2), f"Изменился исходный документ {idx}. Проверьте копию.")
    def headers(h):
        return {int(m[1]):" ".join(m[2].split()) for m in re.finditer(r"(?:^|(?<=/))\s*(\d+)\s*;([^/]*)/",h) if int(m[1]) not in (1,28,39,50,51)}
    require(headers(b1[0])==headers(b2[0]),f"Изменилась конфигурация схемы {headers(b1[0])} / {headers(b2[0])}")
    return {"loadCount":len(l2),"rsuCount":len(r2),"caseCount":len(n2),"verified":True}

def main(args):
    op, *a=args
    if op=="validate":
        plan=read(a[0])
        loads,rows=validate(plan)
        result={"status":"valid","cases":len(plan["cases"]),"newLoads":len(loads),"rsu":len(rows),"rsn":len(plan.get("rsn",[]))}
    elif op=="build":
        plan=read(a[0])
        build(plan,*a[1:])
        result={"mode":plan["mode"],"rsn":plan.get("rsn",[]),"caseCount":len(plan["cases"]),
                "labels":[LABELS[o["kind"]] for o in plan.get("rsu",[])],"settings":plan.get("rsu",[])}
    elif op=="check":
        result=compare(*a)
    elif op=="read":
        _,names,loads,rsu=parse(a[0])
        result={"units":"tf","length":"m","names":names,"loads":[dict(target=t,code=k,direction=d,case=i,values=v) for t,k,d,i,v in loads],"rsuRows":rsu}
    else: raise ValueError(op)
    print(json.dumps(result,ensure_ascii=True,allow_nan=False))

if __name__=="__main__":
    try: main(sys.argv[1:])
    except Exception as e:
        print(json.dumps({"error":str(e)},ensure_ascii=True))
        sys.exit(1)
