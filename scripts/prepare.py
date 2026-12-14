"""Параметрические задания. Записывает полностью развёрнутую модель и план статических нагрузок."""
from copy import deepcopy
from pathlib import Path
import math
import re
import sys
import json

import grid
import slab
from loadplan import read, validate, fields, require, integer, num


def literal(value):
    """Формат шестизначных чисел в строке жёсткости таблицы 9."""
    text = format(value, ".6g")
    return re.sub(r"e([+-])(\d+)", lambda m:"e"+m[1]+m[2].zfill(3), text)


def section(i, profile, plate=False):
    require(isinstance(profile,dict),"Сечение должно быть объектом JSON")
    color = profile.get("color", "#176d88" if i % 2 else "#ae5933")
    require(isinstance(color,str) and re.fullmatch(r"#[a-f0-9]{6}", color),
            "Нужен цвет в формате #rrggbb, строчные латинские буквы и цифры")
    if "profile" in profile:
        from profiles import steel
        fields(profile,["profile","shape"],["color"])
        require(not plate,"Стальной профиль предназначен для стержней")
        return steel(i,profile["profile"],profile["shape"],color)
    dims = ["thickness"] if plate else ["width","height"]
    fields(profile, ["E_MPa","nu","density"]+dims, ["color"])
    E = literal(num(profile["E_MPa"], "E_MPa", 0.001) * 1000 / 9.80665)
    rho = literal(num(profile["density"], "density", 0, 1000))
    nu = literal(num(profile["nu"], "nu", 0, 0.499))
    dimension = [literal(num(profile[key], key, 0.00001, 100) * 100) for key in dims]
    if plate:
        kind = 36
        body = (f"Ro:{rho} E:{E} V:{nu} H:{dimension[0]} E2:0 V2:0 G2:0 fL:0 WLKE:1 WLKG:1 PLKE:1 PLKG:1 "
                "Orto_b1:0 Orto_b2:0 Orto_E1:0 Orto_E2:0 Orto_Eb:0 Orto_h:0 Orto_h1:0 Orto_h2:0 HD:0 ORTO:0 "
                "NGrndPar:0 NEL:0 Priz9:1 m_TipFE:0 TypeAr:0 IsRigParamChanges:0 IsNormPlateSect:0 "
                "Sdvig:0, IsIter:0, Uli:0 NZ:10 UseSixDOF:0 PLATE_END")
    else:
        kind = 0
        # Штатная параметрическая строка из импорта S0. Устаревшие производные EF/EI не переносятся.
        body = (f"Ro:{rho} E:{E} B:{dimension[0]} H:{dimension[1]} NGrndPar:-1 GF:0 nFlags:0 "
                f"Length:0 B_:0 H_:0 NEL:0 UseRbNel:0 BAR_END Mu:{nu} EF:-1 EIy:-1 EIz:-1 "
                "GIk:-1 GFz:-1 GFy:-1 IsRigParamChanges:0 IsSavedAsKoef:0 IsNormSect:0 IsIter:0 Uli:0 STD_END")
    return [i,kind,color,None,body,None,None,None,None]


def resolve(select, groups, subject):
    """Селектор действует на КЭ или узлы. Индексы осей и этажей считаются с единицы."""
    if isinstance(select, list):
        require(select and len(set(select)) == len(select), "Нужны уникальные номера объектов")
        return [integer(n,"Номер объекта") for n in select]
    if isinstance(select, str):
        select={"group":select}
    fields(select,["group"],["level","i","j","piece"])
    tag=select["group"]
    for k in ("i","j","level"):
        if k in select:
            integer(select[k],k,0 if k=="level" else 1)
    if tag=="all":
        require(len(select)==1,"Группа all не поддерживает ограничения")
        result=groups[subject]
    elif tag in ("columns","beamsX","beamsY"):
        require(subject=="elements" and "members" in groups, "Нужна группа стержней")
        piece=select.get("piece","all")
        require(piece in ("first","last","all") or integer(piece,"piece"), "Нужен номер участка, first или last")
        result=[]
        for m in groups["members"]:
            if m["kind"]!=tag or not all(k not in select or m[k]==select[k] for k in ("i","j","level")):
                continue
            ids=m["elements"]
            if piece=="all":
                result.extend(ids)
            else:
                if isinstance(piece,int): require(piece<=len(ids),"Указан отсутствующий участок пролёта")
                at=0 if piece=="first" else -1 if piece=="last" else piece-1
                result.append(ids[at])
    elif tag=="joints":
        require(subject=="nodes" and "piece" not in select, "Укажите узлы сетки без piece")
        if "levels" in groups:
            joints=[dict(j, level=lev["level"]) for lev in groups["levels"] for j in lev["joints"]]
        else:
            require("level" not in select and "joints" in groups,"Нет осей плиты или указан этаж")
            joints=groups["joints"]
        result=[j["node"] for j in joints if all(k not in select or j[k]==select[k] for k in ("i","j","level"))]
    elif tag=="plates":
        require(subject=="elements" and "cells" in groups and "piece" not in select and "level" not in select,
                "Нужна группа КЭ плиты")
        result=[c["element"] for c in groups["cells"] if all(k not in select or c[k]==select[k] for k in ("i","j"))]
    elif tag in ("supports","boundary"):
        require(subject=="nodes" and tag in groups and len(select)==1, "Нужны номера узлов без фильтров")
        result=groups[tag]
    else:
        raise ValueError(f"Неизвестная группа {tag!r}")
    require(isinstance(result,list) and result and len(result)==len(set(result)), f"Пустая или неоднозначная группа {select}")
    return sorted(result)


def bar_options(model, groups, options):
    require(isinstance(options,list), "details должен быть массивом")
    ends={}
    assignments={"designSections":{}, "angles":{}}
    known=set(groups["elements"])
    for row in options:
        fields(row,["targets"],["sections","angle","start","end"])
        require(len(row)>1 and model["systemLabel"] in (2,5),"Укажите параметры стержней")
        for eid in resolve(row["targets"],groups,"elements"):
            require(eid in known, f"Нет КЭ {eid}")
            for prop,out in (("sections","designSections"),("angle","angles")):
                if prop in row:
                    require(eid not in assignments[out],f"Повтор {prop} в КЭ {eid}")
                    assignments[out][eid]=row[prop]
            for end in ("start","end"):
                if end in row:
                    current=ends.setdefault(eid,{})
                    require(end not in current and isinstance(row[end],list), f"Повтор или ошибка {end} в КЭ {eid}")
                    current[end]=row[end]
    if ends:
        require("hinges" not in model, "Укажите шарниры одним способом")
        model["hinges"]=[[e,v.get("start",[]),v.get("end",[])] for e,v in sorted(ends.items())]
    for key, changes in assignments.items():
        if changes:
            require(key not in model, f"Укажите {key} одним способом")
            model[key]=[list(r) for r in sorted(changes.items())]


def prepare(spec):
    require(isinstance(spec,dict),"Нужен объект JSON")
    sources=set(spec)&{"grid","slab","model"}
    require(len(sources)==1,"Нужен ровно один объект grid, slab или model")
    key=next(iter(sources))
    fields(spec,[key,"loads"],["catalog","details"])
    raw=deepcopy(spec[key])
    require(isinstance(raw,dict) and raw.get("systemLabel") in (2,3,5),"Проверьте признак схемы")
    plate=raw["systemLabel"]==3
    if "catalog" in spec:
        rules=spec["catalog"]
        require("stiffnesses" not in raw and isinstance(rules,list) and rules,
                "При catalog не задавайте готовые строки stiffnesses")
        if plate:
            require(len(rules)==1, "Сетка плиты использует одно сечение")
        raw["stiffnesses"]=[section(i,p,plate) for i,p in enumerate(rules,1)]
    if key=="model":
        model,groups=raw,dict(systemLabel=raw["systemLabel"])
    else:
        model,groups=(grid if key=="grid" else slab).build(raw)
    require(not model.get("loadValues"),"Нужны расчётные нагрузки")
    report=(slab if plate else grid).audit(model)
    if report["status"] != "ok":
        raise ValueError("Ошибки при проверке геометрии. "+json.dumps(report["errors"][:4],ensure_ascii=False))
    if key == "model":
        # В выгрузке COM есть строки и для узлов без закреплений.
        groups["supports"] = [node for node, *axes in model["restraints"]
                              if any(axis in (1, "1") for axis in axes)]
    groups.update(nodes=[r[0] for r in model["nodes"]],elements=[r[0] for r in model["elements"]])
    bar_options(model, groups, spec.get("details",[]))
    plan=deepcopy(spec["loads"])
    for case in plan["cases"]:
        for load in case["loads"]:
            load["targets"]=resolve(load["targets"],groups,"nodes" if load["kind"]=="node" else "elements")
    nodes={i:xyz for i,*xyz in model["nodes"]}
    bars={i:[typ,*map(int,str(connect).split(","))] for i,typ,connect in model["elements"]}
    added,rows=validate(plan,(nodes,bars,model["systemLabel"]))
    has_weight="selfWeight" in model
    require(not has_weight or plan["mode"]=="extend","В новом проекте для сохранения собственного веса используйте extend, иначе уберите selfWeight")
    if has_weight:
        require(model["assignments"] and len(model["assignments"])==len(bars),"Назначьте все жёсткости")
    present={r[3] for r in added} | ({1} if has_weight else set())
    require(present==set(range(1,1+len(plan["cases"]))),"Есть пустые загружения")
    report.update(cases=len(plan["cases"]),newLoads=len(added),rsu=len(rows),rsn=len(plan.get("rsn",[])))
    return model, groups, plan, report


def changes(old_path,new_path):
    """Проверка совместимости вариантов для перемещения узлов в текущей вкладке."""
    old,new=read(old_path),read(new_path)
    before,after=old.pop("nodes"),new.pop("nodes")
    if old!=new or old.get("systemLabel") not in (2,5) or len(before)!=len(after):
        return None
    if [r[0] for r in before]!=[r[0] for r in after]:
        return None
    def axes(rows):
        xyz={i:p for i,*p in rows}
        for _,kind,conn in old["elements"]:
            if kind!=10:
                raise ValueError("Ожидался стержень КЭ 10")
            a,b=(xyz[int(v)] for v in conn.split(","))
            length=math.dist(a,b)
            yield from ((y-x)/length for x,y in zip(a,b))
    # При разворотах местных осей и смене направления веса требуется новый импорт.
    if any(not math.isclose(x,y,abs_tol=1e-12,rel_tol=1e-12) for x,y in zip(axes(before),axes(after))):
        return None
    return [b for a,b in zip(before,after) if a!=b]


def main(args):
    if len(args)==3 and args[0]=="changes":
        rows=changes(*args[1:])
        print(json.dumps({"compatible":rows is not None, "rows":rows},allow_nan=False))
        return
    if len(args)!=2:
        raise ValueError("python prepare.py <задание JSON> <новый каталог>")
    source,dirname=map(Path,args)
    data=read(source)
    model,groups,plan,report=prepare(data)
    dirname.mkdir(parents=True,exist_ok=False)
    for name,payload in (("study",data),("model",model),("groups",groups),("loads",plan),("audit",report)):
        with (dirname/f"{name}.json").open("x", encoding="utf-8") as f:
            json.dump(payload,f,ensure_ascii=False,indent=2,allow_nan=False)
    print(json.dumps(report,ensure_ascii=True,allow_nan=False))


if __name__=="__main__":
    try:
        main(sys.argv[1:])
    except (ValueError, KeyError, TypeError, IndexError, OSError, ArithmeticError, AttributeError) as err:
        print(json.dumps(dict(status="failed",message=str(err)),ensure_ascii=True))
        sys.exit(1)
