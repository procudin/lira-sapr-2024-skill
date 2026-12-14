"""Автономный просмотр стержней и плит ЛИРА-САПР 2024 по model.json и CSV."""
import argparse
import base64
import csv
import hashlib
import io
import json
import math
import re
from pathlib import Path

U = "X Y Z UX UY UZ W".split()
F = "N MX MY QZ MZ QY RY RZ BW TW".split()
P = "NX NY NZ TXY TXZ MX MY MXY QX QY RZ".split()
LENGTH = {0: ("м", 1), 1: ("см", .01), 2: ("мм", .001), 3: ("фт", .3048), 4: ("дюйм", .0254)}
FORCE = {0: "гс", 1: "кгс", 2: "тс", 3: "Н", 4: "кН", 5: "МН", 6: "lbf", 7: "kip"}


def read(folder, name, required=False):
    path = folder / name
    if not required and not path.exists():
        return {}
    data = json.loads(path.read_text(encoding="utf-8-sig"))
    if not isinstance(data, dict):
        raise ValueError(f"{name} должен содержать объект JSON")
    return data


def real(raw):
    value = float(str(raw).strip().replace(",", "."))
    if not math.isfinite(value) or abs(value) > 1e100:
        raise ValueError(f"Недопустимое число {raw!r}")
    return value


def ident(raw):
    if not re.fullmatch(r"[0-9]+", str(raw).strip()) or not 1 <= int(raw) <= 2**31 - 1:
        raise ValueError(f"Неверный номер {raw!r}")
    return int(raw)


def units(source, warnings):
    codes = {str(k).lower(): str(v) for k, v in (source or {}).items()}

    def find(k, domain):
        s = codes.get(k, "")
        return domain.get(int(s)) if s.isdigit() else None

    g = find("geometry", LENGTH)
    d = find("displacements", LENGTH)
    f = find("force", FORCE)
    l = find("forcelength", LENGTH)
    if not all((g, d, f, l)):
        warnings.append("В model.json неполные коды единиц. Неизвестные единицы не пересчитывались.")
    return {"g": g[0] if g else "ед. модели", "d": d[0] if d else "ед. CSV",
            "ratio": d[1] / g[1] if d and g else None,
            "f": f or "ед. CSV", "m": f + "·" + l[0] if f and l else "ед. CSV",
            "pq": f + "/" + l[0] if f and l else "ед. CSV",
            "pm": f + "·" + l[0] + "/" + l[0] if f and l else "ед. CSV"}


def rows_of(value):
    # PowerShell can unwrap a table with a single row.
    if not value:
        return []
    if isinstance(value, dict) or not isinstance(value[0], (list, dict)):
        return [value]
    return value


def geometry(data):
    label = ident(data["systemLabel"])
    if label not in (2, 3, 5):
        raise ValueError("Поддерживаются признаки схемы 2, 3 и 5")
    nodes, bars = {}, {}
    for i, x, y, z in rows_of(data["nodes"]):
        k = ident(i)
        if k in nodes:
            raise ValueError(f"Повтор номера узла {k}")
        nodes[k] = [k, real(x), real(y), real(z)]
    for i, kind, pair in rows_of(data["elements"]):
        k = ident(i)
        if isinstance(pair, str):
            pair = re.split(r"\s*[,;]\s*|\s+", pair.strip())
        if not isinstance(pair, (list, tuple)) or len(pair) != (4 if label == 3 else 2):
            raise ValueError(f"Неподдерживаемое число узлов у элемента {k}")
        ids = list(map(ident, pair))
        if k in bars or any(j not in nodes for j in ids) or len(set(ids)) != len(ids):
            raise ValueError(f"Проверьте номер и узлы элемента {k}")
        if label == 3:
            pts = [nodes[j][1:] for j in ids]
            if (ident(kind) != 11 or len({tuple(p) for p in pts}) != 4
                    or [len(set(v)) for v in zip(*pts)] != [2, 2, 1]):
                raise ValueError(f"Для схемы 3 нужен прямоугольный КЭ 11 в плоскости XY, проверьте № {k}")
        bars[k] = [k, ident(kind), *ids]
    if label == 3 and len({p[3] for p in nodes.values()}) > 1:
        raise ValueError("Поддержана плита на одной отметке Z")
    if not nodes or not bars:
        raise ValueError("Пустая геометрия")
    fixed, assigned, sections = {}, {}, {}
    for row in rows_of(data.get("restraints")):
        k = ident(row[0])
        flags = [axis for axis, flag in zip(U, row[1:]) if flag not in (None, "", 0, "0", False)]
        if flags and k in nodes:
            fixed[k] = flags
    for row in rows_of(data.get("assignments")):
        if row[1] not in (None, "", 0, "0"):
            assigned[ident(row[0])] = ident(row[1])
    for row in rows_of(data.get("stiffnesses")):
        if len(row) >= 5:
            sections[ident(row[0])] = str(row[4] or "")
    return label, nodes, bars, fixed, assigned, sections


def read_rows(folder, code, required, plate):
    family = 2 if plate and code in (6, 8, 58) else 1
    pattern = f".{code}_{family}.full.csv"
    files = [p for p in folder.iterdir() if p.name.lower().endswith(pattern)]
    if not files and not required:
        return
    if len(files) != 1:
        raise ValueError(f"Ожидался один файл *{pattern}, найдено {len(files)}")
    p = files[0]
    content = p.read_bytes()
    try:
        text = content.decode("utf-8-sig")
    except UnicodeDecodeError:
        text = content.decode("cp1251")
    rows = csv.reader(io.StringIO(text, newline=""), delimiter=";", strict=True)
    titles = [s.strip().upper() for s in next(rows, [])]
    required_keys = {"ID", "CODE", "СУПЭЛЕМ"}
    required_keys.update({"УЗЕЛ", "X", "Z"} if code in (5, 23)
                         else {"ЭЛЕМ", "УЗЕЛ", "MX", "MY"} if plate
                         else {"ЭЛЕМ", "N", "НС" if code == 8 else "СЕЧ"})
    if code == 8:
        required_keys.add("ЗАГРУЖЕНИЯ")
    if not required_keys.issubset(titles) or any(t and titles.count(t) > 1 for t in titles):
        raise ValueError(f"{p.name} — неверные заголовки таблицы")
    count = 0
    for fields in rows:
        if not any(t.strip() for t in fields):
            continue
        r = {h: s.strip() for h, s in zip(titles, fields) if h}
        where = f"{p.name}, строка {rows.line_num}"
        try:
            if re.fullmatch(r"\d+-S", r["CODE"], re.I):
                yield where, fields[2].strip(), None
                continue
            if len(fields) < len(titles) - int(not titles[-1]):
                raise ValueError("Оборванная строка данных")
            if r["СУПЭЛЕМ"] not in ("0", ""):
                raise ValueError("Суперэлементы требуют отдельной нумерации")
            yield where, fields[2].strip(), r
            count += 1
        except (IndexError, KeyError, ValueError) as e:
            raise ValueError(f"{where} — {e}") from e
    if not count:
        raise ValueError(f"{p.name} не содержит данных")


R = "FX FY FZ MX MY MZ".split()


def read_reactions(folder, label, nodes, bars, fixed, groups, warnings):
    path = folder / "reactions.json"
    if not path.exists():
        return None
    try:
        data = read(folder, "reactions.json")
        status = data.get("status")
        if status not in ("ok", "review"):
            warnings.append("Опорные реакции скрыты. Проверка не пройдена или статус неизвестен. См. reactions.json.")
            return "failed"
        if status == "review":
            warnings.append("Реакции требуют ручной проверки. См. предупреждения в reactions.json.")
        if label == 3 or data.get("systemLabel", label) != label:
            warnings.append("Реакции не показаны. Требуется совпадающая стержневая схема.")
            return None
        units = data.get("units") or {}
        if units.get("force") != "kN" or units.get("moment") != "kN*m":
            warnings.append("В reactions.json неизвестные единицы. Реакции скрыты.")
            return None
        counts = data.get("counts") or {}
        if counts.get("nodes", len(nodes)) != len(nodes) or counts.get("elements", len(bars)) != len(bars):
            warnings.append("Число узлов или элементов отличается от reactions.json. Реакции скрыты.")
            return None
        if data.get("input_checked") is not True:
            status = "review"
            warnings.append("В reactions.json нет подтверждения сверки с input.txt.")
        staged = {}
        for mode, field in (("case", "cases"), ("rsn", "rsn")):
            for entry in rows_of(data.get(field)):
                k = (mode, ident(entry["id"]))
                if k not in groups or entry.get("status") not in ("ok", "review"):
                    continue
                if k in staged:
                    raise ValueError("Повтор результата")
                if entry.get("status") == "review":
                    status = "review"
                reactions = {}
                for row in rows_of(entry.get("reactions")):
                    i = ident(row["node"])
                    if i not in fixed or i in reactions:
                        raise ValueError("Неизвестный или повторный номер опоры")
                    reactions[i] = [i] + [real(row[c]) for c in R]
                if not reactions or reactions.keys() != fixed.keys():
                    continue
                balance = []
                for item in ("external", "support_sum", "residual", "tolerance"):
                    parts = entry.get(item) or {}
                    balance.append([real(parts[c]) if parts.get(c) is not None else None for c in R])
                staged[k] = (list(reactions.values()), balance)
        if status == "review" and data.get("status") == "ok" and data.get("input_checked") is True:
            warnings.append("Для части вариантов реакций требуется ручная проверка.")
        if len(staged) != sum(kind != "rsu" for kind, i in groups):
            warnings.append("Часть вариантов не имеет полного набора реакций. Для них таблица опор скрыта.")
            status = "review"
        for k, (values, balance) in staged.items():
            groups[k]["r"] = sorted(values)
            groups[k]["balance"] = balance
        return status
    except (ValueError, KeyError, TypeError, IndexError, AttributeError, OSError):
        warnings.append("Не удалось сопоставить reactions.json со схемой. Реакции не показаны.")
        return "failed"


def details(model, bars, plate, warnings):
    releases, counts, angles = {}, {}, {}
    if plate:
        return releases, counts, angles
    try:
        for i, *row in rows_of(model.get("table15")):
            i = ident(i)
            if i not in bars or len(row) != 14:
                raise ValueError
            # Empty cells are rigid. In each block of 7, only an explicit zero releases MY.
            ends = [j + 1 for j in (0, 1)
                    if row[4 + 7*j] not in ("", None) and real(row[4 + 7*j]) == 0]
            if ends:
                releases[i] = ends
        for i, value in rows_of(model.get("table22")):
            counts[ident(i)] = ident(value)
        for i, value in rows_of(model.get("table17")):
            angles[ident(i)] = real(value)
    except (ValueError, KeyError, TypeError, IndexError):
        warnings.append("Часть сведений о шарнирах, сечениях и ориентации недоступна.")
    return releases, counts, angles


def input_loads(back, nodes, bars, plate, groups, warnings):
    def dist(x):
        return str(int(x)) if x.is_integer() else str(x)

    rows = []
    if not back or "loads" not in back:
        return rows
    if back.get("units") != "tf" or back.get("length") != "m":
        warnings.append("В readback.json ожидались тс и м. Таблица нагрузок не построена.")
        return rows
    missing = 0
    for i, item in enumerate(rows_of(back["loads"]), 1):
        try:
            t, g, d = (ident(item[k]) for k in ("target", "case", "direction"))
            code = int(str(item["code"]))
            if not (1 <= d <= 6 and ("case", g) in groups):
                raise ValueError
            if code not in (0, 5, 6, 7, 15, 16, 17) or t not in (nodes if code == 0 else bars):
                raise ValueError
            values = list(map(real, item["values"]))
            axis = R[d - 1] + ("₁" if 0 < code < 10 else "")
            moment = d > 3
            obj = "Узел" if code == 0 else "Пластина" if plate else "Стержень"
            load_unit = "кН·м" if moment else "кН"
            scale = 9.80665
            ends = None
            if code == 0:
                v, extra = values
                if extra != 0:
                    raise ValueError
                kind, ref = ("Момент" if moment else "Сила"), "В узле"
            else:
                v, x, v2, y = values
                if code % 10 == 5:
                    if y or (not plate and v2):
                        raise ValueError
                    kind = "Момент" if moment else "Сила"
                    ref = f"x = {dist(x)} м, y = {dist(v2)} м" if plate else f"От начала {dist(x)} м"
                elif code % 10 == 6:
                    if x or v2 or y:
                        raise ValueError
                    kind, ref = ("Давление" if not moment else "Момент"), "По площади"
                    if not plate:
                        kind, ref = ("Равномерная" if not moment else "Момент"), "По длине"
                    load_unit += "/м²" if plate else "/м"
                else:
                    if plate:
                        raise ValueError
                    kind, ref = "Трапеция", f"От начала {dist(x)} → {dist(y)} м"
                    ends = v2 * scale
                    load_unit += "/м"
            rows.append([i, g, obj, t, code, kind, "Местная" if 0 < code < 10 else "Общая",
                         axis, v * scale, ends, load_unit, ref.replace(".", ",")])
        except (ValueError, TypeError, KeyError, IndexError):
            missing += 1
    if missing:
        warnings.append(f"Неполные или неподдержанные записи нагрузок не показаны — {missing}. См. readback.json.")
    return rows


def load(folder):
    model = read(folder, "model.json", True)
    plan = read(folder, "plan.json")
    back = read(folder, "readback.json")
    check = read(folder, "check.json")
    warnings = []
    label, nodes, bars, fixed, assigned, sections = geometry(model)
    plate = label == 3
    unit = units(model.get("units"), warnings)
    names = {"case": {}, "rsn": {}}
    factors = {}
    for i, c in enumerate(rows_of(model.get("cases")), 1):
        if isinstance(c, list) and len(c) > 1:
            names["case"][ident(c[0])] = str(c[1] or "")
        elif isinstance(c, dict):
            names["case"][ident(c.get("id", i))] = str(c.get("name") or "")
    for k, name in (back.get("names") or {}).items():
        names["case"][ident(k)] = str(name)
    for i, c in enumerate(rows_of(plan.get("cases")), 1):
        if isinstance(c, dict):
            names["case"][ident(c.get("id", i))] = str(c.get("name") or "")
    for source in (model, plan, back):
        for i, c in enumerate(rows_of(source.get("rsn")), 1):
            if isinstance(c, dict):
                k = ident(c.get("id", i))
                if c.get("name"):
                    names["rsn"][k] = str(c["name"])
                if isinstance(c.get("factors"), list):
                    factors[k] = [real(v) for v in c["factors"]]
    groups = {}
    mismatched_labels = set()
    for code in (5, 6, 23, 58, 8):
        mode = "case" if code in (5, 6) else ("rsu" if code == 8 else "rsn")
        disp = code in (5, 23)
        keys = U if disp else P if plate else F
        seen = set()
        for where, caption, r in read_rows(folder, code, code in (5, 6), plate):
            try:
                if mode == "rsu":
                    if r is None:
                        continue
                    gid = 0
                else:
                    # For table 58 the third column has no name. Code may be unrelated.
                    match = re.match(r"^(\d+)(?:\s|$|\()", caption)
                    if not match:
                        raise ValueError(f"Нельзя определить номер по подписи {caption!r}")
                    gid = ident(match[1])
                    if " - " in caption:
                        cname = caption.split(" - ", 1)[1].strip()
                        old = names[mode].get(gid)
                        if cname and (not old or old.casefold() != cname.casefold()):
                            if old:
                                mismatched_labels.add((mode, gid))
                            names[mode][gid] = cname
                if r is None:
                    continue
                rid = ident(r["ID"])
                obj = ident(r["УЗЕЛ" if disp else "ЭЛЕМ"])
                if obj not in (nodes if disp else bars):
                    raise ValueError(f"В model.json отсутствует объект № {obj}")
                row = [obj]
                if not disp:
                    if plate:
                        if r["УЗЕЛ"].upper() not in ("C", "С"):
                            raise ValueError("Ожидались усилия в центре пластин C")
                        row.append("C")
                    else:
                        row.append(ident(r["НС" if code == 8 else "СЕЧ"]))
                    if code != 8:
                        kind = r.get("ТИП ЭЛЕМ" if plate else "КОЭ/ТИП КЭ", "").split("/")[-1].strip()
                        if kind.isdigit() and int(kind) != bars[obj][1]:
                            raise ValueError(f"Тип элемента № {obj} отличается от model.json")
                key = (rid,) if code == 8 else (gid, *row)
                if key in seen:
                    raise ValueError(f"Повтор результата {key}")
                seen.add(key)
                values = [real(r[x]) if r.get(x) else None for x in keys]
                if not any(v is not None for v in values):
                    raise ValueError("Пустая строка результата")
                row.extend(values)
                if code == 8:
                    row.extend([rid, r["ЗАГРУЖЕНИЯ"], r.get("Г", ""), r.get("КРТ", ""),
                                r.get("СТ", ""), r.get("КС", "")])
                g = groups.setdefault((mode, gid), {"mode": mode, "id": gid, "u": [], "f": []})
                g["u" if disp else "f"].append(row)
            except (KeyError, ValueError, IndexError) as exc:
                raise ValueError(f"{where} — {exc}") from exc
    if mismatched_labels:
        warnings.append("Часть названий отличалась от плана. Использованы подписи выгрузки.")
    if not groups:
        raise ValueError("Нет результатов")
    releases, section_counts, angles = details(model, bars, plate, warnings)
    for mode, title in (("case", "загружений"), ("rsn", "РСН")):
        absent = sorted(i for i in names[mode] if (mode, i) not in groups)
        if absent:
            warnings.append(f"В выгрузке нет результатов для {title} с номерами {absent}.")
    partial = 0
    for (mode, gid), g in groups.items():
        g["name"] = names.get(mode, {}).get(gid, "")
        g["u"].sort(key=lambda row: row[0])
        g["f"].sort(key=lambda row: (row[0], row[1]))
        if mode == "rsn" and gid in factors:
            g["factors"] = factors[gid]
        if mode != "rsu":
            # При чтении уже исключены дубликаты пар (КЭ, сечение).
            observed = {}
            for eid, section, *_ in g["f"]:
                observed[eid] = observed.get(eid, 0) + 1
            incomplete = len(g["u"]) != len(nodes) or len(observed) != len(bars)
            if not plate:
                incomplete |= any(observed.get(eid) != n for eid, n in section_counts.items())
                incomplete |= any(sec > section_counts[eid] for eid, sec, *_ in g["f"] if eid in section_counts)
            if incomplete:
                partial += 1
    if partial:
        warnings.append(f"Неполные наборы перемещений или усилий — {partial}. Пропуски не заменены нулями.")
    verification = None
    if check:
        counts = check.get("counts") or {}
        verification = {"status": str(check.get("status", "не указан")),
                        "delta": counts.get("mismatches"), "deltaRsu": counts.get("rsu_mismatches"),
                        "zero": counts.get("zero_limited")}
        if counts.get("zero_limited"):
            warnings.append(f"Часть значений проверена с учётом отсечения малых чисел при экспорте CSV. "
                            f"Число таких сравнений — {counts['zero_limited']}.")
        if check.get("status") != "ok" or verification["delta"] or verification["deltaRsu"]:
            delta = " / ".join("—" if verification[k] is None else str(verification[k])
                               for k in ("delta", "deltaRsu"))
            warnings.append("Проверка check.json — " + verification["status"]
                            + ". Расхождения РСН / РСУ — " + delta + ". См. подробности в check.json.")
    reaction = read_reactions(folder, label, nodes, bars, fixed, groups, warnings)
    loads = input_loads(back, nodes, bars, plate, groups, warnings)
    return {"title": str(model.get("title") or folder.resolve().name), "label": label,
            "reaction": reaction, "R": R, "releases": releases, "counts": section_counts, "angles": angles, "loads": loads,
            "nodes": list(nodes.values()), "bars": list(bars.values()), "fixed": fixed,
            "assigned": assigned, "sections": sections, "groups": list(groups.values()),
            "units": unit, "warnings": warnings, "check": verification, "U": U, "F": P if plate else F}


PAGE = r"""<!doctype html>
<html lang="ru"><head>
<meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'sha256-@@HASH@@'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'">
<title>Результаты · ЛИРА-САПР 2024</title>
<style>
*{box-sizing:border-box}
:root{--ink:#172e47;--muted:#51677a;--line:#d8e2eb;--p:#006c67;--n:#b44224;--bg:#f1f5f8;--accent:#1460bf}
body{margin:0;background:var(--bg);color:var(--ink);font:14px/1.5 "Segoe UI",Arial,sans-serif;font-variant-numeric:tabular-nums}
[hidden]{display:none!important}main{max-width:1550px;margin:auto;padding:26px 3.2vw 36px}
header,.row,.tools,.legend,.foot{display:flex;align-items:center;gap:10px;flex-wrap:wrap}
header,.row,.foot{justify-content:space-between}header{margin-bottom:18px}
.eyebrow{font-weight:700;font-size:12px;letter-spacing:1.55px;color:var(--p)}
h1,h2,h3,p{margin:0}h1{font-size:clamp(23px,2.4vw,32px);line-height:1.25;overflow-wrap:anywhere;letter-spacing:-.6px}
h2{font-size:17px;font-weight:650}h3{font-size:14px;font-weight:650;margin:12px 0 7px}
small,.small,.legend,footer,.foot,.desc{font-size:12px;color:var(--muted)}
#meta{font-weight:550;color:var(--muted)}.box{background:#fff;border:1px solid var(--line);border-radius:13px;min-width:0}
.tools{gap:9px;align-items:flex-end}.filters{display:grid;grid-template-columns:1fr 2fr 1fr 1fr;gap:12px;padding:13px 18px}
label{display:flex;flex-direction:column;gap:4px;color:var(--muted);font-size:12px;font-weight:550;min-width:0}
button,input,select{min-width:0;font:inherit;color:var(--ink);border:1px solid #c7d4df;border-radius:7px;background:white;padding:7px 10px;min-height:35px}
select,input{font-size:14px;font-weight:500;max-width:100%}select,button,summary{cursor:pointer}button{font-weight:550}
button:not(:disabled):hover,.click:hover{background:#e8f4f3;color:#035956}button:disabled,select:disabled,input:disabled{opacity:.5;cursor:default}
:focus-visible{outline:3px solid #4592f6;outline-offset:1px}button.primary{color:white;background:#006961;border-color:transparent}
button.primary:hover{background:#004e49;color:white}label.inline{display:inline-flex;flex-direction:row;align-items:center;gap:6px;min-height:35px}
input[type=checkbox]{accent-color:var(--p);min-height:14px;margin:0}input[type=range]{accent-color:var(--p);width:105px;padding:0;min-height:22px}
input[type=number]{width:106px}#scale{width:96px}#find{width:125px}
.warn{padding:9px 16px;margin:11px 0;background:#fff2da;border:1px solid #e8cf99;border-radius:8px;color:#744817}
#subtitle{padding:8px 18px 0;overflow-wrap:anywhere}.panels{display:grid;grid-template-columns:minmax(0,1.88fr) minmax(340px,1fr);gap:15px;margin:15px 0}
.paneltop,.inside,.tabletop{padding:14px 18px}.paneltop{border-bottom:1px solid var(--line)}.inside{padding-top:10px}
#scene{display:block;width:100%;height:clamp(335px,45vh,575px);cursor:crosshair;touch-action:none;background:
linear-gradient(#e9eff4 1px,transparent 1px),linear-gradient(90deg,#e9eff4 1px,transparent 1px),#fbfcfe;background-size:28px 28px}
#scene:active{cursor:grabbing}.legend{gap:12px;padding:7px 17px;border-block:1px solid var(--line);background:#fafcfd}
.pos{color:var(--p)}.neg{color:var(--n)}.strong{font-weight:700}.legend b{font-size:15px}
#orbit{padding:8px 18px;background:#fafcfd}.inside .desc{margin-top:7px}
#extrema{display:grid;grid-template-columns:1fr 1fr;gap:8px;margin:8px 0 0}
#extrema button{text-align:left;padding:8px 10px;display:grid;gap:1px;background:#f5f8fb;overflow-wrap:anywhere;border-color:#e0e9ef}
#extrema strong{font-size:17px}#extrema button:last-child{grid-column:span 2;display:flex;align-items:center;justify-content:space-between;gap:8px;flex-wrap:wrap}
#extrema button:hover{border-color:var(--p)}#chosen{padding-top:12px;margin:12px 0 2px;border-top:1px solid var(--line)}
#loc{font-size:13px;width:100%;line-height:1.65;color:#41566d;overflow-wrap:anywhere}
#chart{max-height:215px;overflow:auto}#chart button{display:grid;grid-template-columns:minmax(60px,auto) 1fr minmax(86px,auto);width:100%;text-align:left;gap:9px;align-items:center;background:transparent;border:0;border-bottom:1px solid #edf2f6;padding:6px;font-size:12px;border-radius:4px}
#chart button:hover,#chart button.active{background:#e8f4f3}#chart strong{text-align:right}
.track{height:16px;position:relative;background:linear-gradient(to right,#edf2f5 49.5%,#8c9cae 49.5% 50.5%,#edf2f5 50.5%);border-radius:3px}
.bar{position:absolute;height:10px;top:3px;border-radius:2px;background:currentColor}#chartNote{margin-top:6px}
.tabletop .tools{margin-top:9px}.extra{margin-top:15px;overflow:hidden}#loadScroll{max-height:400px}#loadSelect{max-width:min(100%,520px)}
#loadRows button{padding:4px 9px;min-height:26px;font-size:13px;font-weight:600;color:#145ea9}
#balance table td:first-child{text-align:left}.scroll{position:relative;overflow:auto;max-height:575px;border-block:1px solid var(--line)}
table{min-width:100%;border-spacing:0;border-collapse:separate;text-align:right;font-size:13px}
th,td{padding:9px 13px;border-bottom:1px solid #e4ecf1;white-space:nowrap}th{position:sticky;top:0;background:#f2f6fa;font-weight:600;z-index:1}
td:first-child,th:first-child{position:sticky;left:0;background:#f7f9fb;text-align:left;font-weight:600;z-index:1}th:first-child{z-index:2}
th small{display:block;font-weight:400}th button{border:0;background:transparent;padding:0;min-height:0}
td.focus,th.focus{background:#e7f4f2;font-weight:650}.click{cursor:pointer}.click.active>td{background:#e3eefc;color:#154682}
.click.active>td:first-child{box-shadow:inset 4px 0 var(--accent)}.foot{padding:11px 18px}.foot button{font-size:13px}
footer{margin-top:14px}summary{font-size:13px;font-weight:600}footer p{margin:7px 0}
@media(max-width:980px){main{padding:19px 16px}.panels{grid-template-columns:1fr}.filters{grid-template-columns:1fr 2fr}
#extrema{grid-template-columns:1fr 1fr 1fr}#extrema button:last-child{grid-column:auto;display:grid;gap:1px}}
@media(max-width:570px){main{padding:12px 9px}.filters{grid-template-columns:1fr 1fr}#variantLabel{grid-column:span 2;grid-row:1}
#modeLabel{grid-column:span 2;grid-row:1}#variantLabel{grid-row:2}.paneltop,.inside,.tabletop,.filters{padding:11px}
#extrema{grid-template-columns:1fr 1fr}#extrema button:last-child{grid-column:span 2;display:flex}h2{font-size:16px}.panels{margin:10px 0;gap:10px}}
@media print{body{background:white}main{padding:0}.tools button,footer,#orbit,.foot button,.tabletop .tools{display:none!important}
.panels{grid-template-columns:58% 40%}#scene{height:310px}.scroll{max-height:none;overflow:visible}
table{font-size:9px}th,td{padding:4px}th small{font-size:9px}tr,.box:not(.records){break-inside:avoid}*{print-color-adjust:exact}}
</style></head>
<body><main>
<header><div><div class="eyebrow">ЛИРА-САПР 2024 · РЕЗУЛЬТАТЫ</div><h1 id="title"></h1></div><div class="tools"><div id="meta"></div><button id="loadsLink" hidden></button></div></header>
<noscript>Для интерактивного просмотра требуется JavaScript. Подключение к сети не нужно.</noscript>
<div id="warn" class="warn" hidden></div>
<section class="box filters">
<label id="modeLabel">Результаты<select id="mode"></select></label>
<label id="variantLabel">Загружение или сочетание<select id="variant"></select></label>
<label>Таблица<select id="kind"></select></label><label>Компонент<select id="component"></select></label>
</section>
<div id="subtitle" class="small" hidden></div>
<div class="panels" id="fig">
<section class="box">
<div class="paneltop row"><h2>Схема</h2><div class="tools">
<select id="projection" aria-label="Проекция"><option>XZ</option><option>YZ</option><option>XY</option><option value="3D">3D</option></select>
<button id="minus" aria-label="Отдалить">−</button><button id="plus" aria-label="Приблизить">+</button>
<button id="home">Вписать</button></div></div>
<div id="orbit" class="tools" hidden><label class="inline">Азимут<input id="az" type="range" min="-180" max="180" value="34"></label>
<label class="inline">Наклон<input id="tilt" type="range" min="-89" max="89" value="25"></label></div>
<canvas id="scene" aria-label="Схема в выбранной проекции. Для точного выбора используйте строку поиска или таблицу."></canvas>
<div class="legend"><span class="neg"><b>●</b> Минус</span><span class="pos"><b>●</b> Плюс</span>
<span>● Ноль</span><span>□ Связи</span><span id="hingeLegend" hidden>○ Шарнир My</span><span style="color:#1460bf">◆ Выбор</span><span id="legend"></span></div>
<div class="inside"><div class="tools">
<label class="inline"><input id="deformed" type="checkbox" checked>Перемещения</label>
<label>Множитель<input id="scale" type="number" placeholder="Авто" min="0" step="any"></label>
<button id="auto">Авто</button>
<label class="inline"><input id="labels" type="checkbox" checked>Номера</label>
</div><p id="explain" class="desc"></p>
<p class="desc">Колесо меняет масштаб, перетаскивание смещает схему. Для совпадающих проекций выбирайте объект по номеру.</p></div>
</section>
<section class="box"><div class="paneltop row"><h2 id="peakTitle"></h2><small id="peakCount"></small></div>
<div class="inside"><div id="extrema"></div><div id="chosen" class="row"><h2 id="itemTitle"></h2><small id="selectedVal"></small></div>
<div id="loc"></div><h3 id="chartTitle"></h3><div id="chart"></div><p id="chartNote" class="desc"></p></div></section>
</div>
<section class="box records">
<div class="tabletop"><div class="row"><h2 id="tableTitle">Таблица</h2><span id="stats" class="small" aria-live="polite"></span></div>
<div class="tools"><label><span id="searchLabel">Номер</span><input id="find" type="number" placeholder="Все" min="1"></label>
<label id="secLabel">Сечение<input id="sec" type="number" placeholder="Все" min="1"></label>
<label id="groupLabel">Группа РСУ<select id="rsuGroup"></select></label>
<label>Знак<select id="sign"><option value="">Любой</option><option value="pos">Плюс</option><option value="neg">Минус</option><option value="nz">Без нулей</option></select></label>
<label>Модуль от<input id="threshold" type="number" min="0" step="any" placeholder="0"></label>
<label>Сортировка<select id="order"><option value="id">По номеру</option><option value="a">По модулю ↓</option><option value="d">Значение ↓</option><option value="u">Значение ↑</option></select></label>
<button id="reset">Все строки</button><button class="primary" id="isolate">Только выбранный</button>
</div></div>
<div class="scroll" id="rows"><table><thead id="head"></thead><tbody id="dataRows"></tbody></table></div>
<div class="foot"><span id="pager"></span><div class="tools"><button id="prev">← Назад</button><button id="next">Вперёд →</button></div></div>
</section>
<section class="box extra" id="balance" hidden>
<div class="paneltop"><div class="row"><h2>Баланс всей рамы</h2><span id="rState"></span></div>
<p class="desc">Реакции опор на раму восстановлены по концевым усилиям. Оси глобальные, положительные моменты по правилу правой руки. В таблице узлов каждый момент относится к своей опоре. Здесь суммы приведены к началу координат и не зависят от фильтров.</p></div>
<div class="scroll"><table><thead id="bhead"></thead><tbody id="brows"></tbody></table></div>
</section>
<section class="box extra" id="loads" hidden>
<div class="paneltop"><div class="row"><h2>Исходные нагрузки</h2><select id="loadSelect" aria-label="Загружение для входных нагрузок"></select></div>
<p class="desc">Знак сохранён как во входных данных ЛИРЫ. Положительное значение действует против выбранной оси. Индекс ₁ обозначает местную ось КЭ. Привязка на стержне отсчитывается от первого узла. Показаны исходные загружения без коэффициентов сочетаний.</p></div>
<div class="scroll" id="loadScroll"><table><thead><tr><th>№</th><th>ЗГ</th><th>Объект</th><th>Вид</th><th>Система</th><th>Компонент</th><th>Величина</th><th>Ед.</th><th>Привязка</th><th>Код</th></tr></thead><tbody id="loadRows"></tbody></table></div>
<div class="foot"><span id="loadInfo"></span><span>Из readback.json · 1 тс = 9,80665 кН · Выберите объект для перехода к схеме</span>
<div class="tools"><button id="loadPrev">← Назад</button><button id="loadNext">Вперёд →</button></div></div></section>
<footer><details><summary>Как читать результаты и единицы</summary>
<p id="unitNote"></p>
<p>Оси X, Y, Z относятся к узлам. Величины UX, UY, UZ — угловые перемещения. Усилия относятся к локальным осям элементов. Пометка «ед. CSV» означает исходные числа без пересчёта и предположений о единицах.</p>
<p>Цвет элемента задаёт значение наибольшего модуля среди его отфильтрованных строк. При равенстве выделяется первая строка. Светло-серые объекты не входят в выборку. Различные строки РСУ могут соответствовать разным комбинациям загружений.</p>
<p>Результаты относятся к переданным файлам. Программа не выполняет расчёт и не проверяет несущую способность.</p>
<p id="check"></p></details></footer></main>
<script type="application/json" id="payload">@@DATA@@</script>
<script>@@JS@@</script></body></html>"""


JS = r"""'use strict';
const $=id=>document.getElementById(id), D=JSON.parse($('payload').textContent);
const nodes=new Map(D.nodes.map(r=>[r[0],r])), bars=new Map(D.bars.map(r=>[r[0],r]));
const plate=D.label===3,meta=2+D.F.length;
const un=D.units, pageSize=30, modes={case:'Загружения',rsn:'РСН',rsu:'РСУ'};
const metricNames={FX:'Fx',FY:'Fy',FZ:'Fz',MX:'Mx',MY:'My',MZ:'Mz',MXY:'Mxy',QX:'Qx',QY:'Qy',QZ:'Qz',UX:'Ux',UY:'Uy',UZ:'Uz'};
const name=k=>metricNames[k]||k;
const sign=x=>x>0?'pos':x<0?'neg':'';
const num=(x,plus=false)=>x==null?'—':(plus&&x>0?'+':'')+String(x).replace('.',',').replace(/^-/,'−');
const unit=k=>isR?(k[0]==='M'?'кН·м':'кН'):['X','Y','Z'].includes(k)?un.d:plate&&['MX','MY','MXY'].includes(k)?un.pm:
  plate&&['QX','QY'].includes(k)?un.pq:plate?'ед. CSV':['N','QY','QZ'].includes(k)?un.f:
  ['MX','MY','MZ'].includes(k)?un.m:'ед. CSV';
const text=(id,x)=>$(id).textContent=x;
function tag(t,s,cls){
 const el=document.createElement(t);if(s!=null)el.textContent=s;if(cls)el.className=cls;return el;
}
function options(id,values,preferred){
 const el=$(id);
 el.replaceChildren(...values.map(([id,n])=>{const op=tag('option',n);op.value=id;return op}));
 if(values.some(([v])=>String(v)===String(preferred)))el.value=preferred;
}
function number(id){return $(id).value===''?null:Number($(id).value)}
function distinct(rows,k){return [...new Set(rows.map(r=>r[k]))].sort()}
function scope(g){return (g.mode==='rsu'?'Все строки РСУ':g.id+(g.name?' · '+g.name:''))}
let group, sets, isU, isR, keys, base, idx, key, values, subset=[], picked, page=0, disps, allById;
let peaks=[], colored, maxAbs=0, camera={zoom:1,x:0,y:0}, screens, screenBars;
const canvas=$('scene'),ctx=canvas.getContext('2d');
const mean=pts=>[0,1,2].map(j=>pts.reduce((x,p)=>x+p[j],0)/pts.length);
let regions=[];
const cells=plate?D.bars.map(([no,t,...ids])=>{
 const ctr=mean(ids.map(k=>nodes.get(k).slice(1)));
 const angle=k=>Math.atan2(nodes.get(k)[2]-ctr[1],nodes.get(k)[1]-ctr[0]);
 return [no,ids.sort((a,b)=>angle(a)-angle(b))];
}):[];
const at=r=>r[idx];
function caption(r){
 return isU?'Узел '+r[0]:'Эл. '+r[0]+(plate?' · центр':' · сеч. '+r[1])+(group.mode==='rsu'?' · № '+r[meta]:'');
}
function renderBalance(){
 $('balance').hidden=!isR;
 if(!isR)return;
 const review=D.reaction!=='ok';
 text('rState',review?'Требуется ручная проверка результатов.':'По данным reactions.json.');
 $('rState').className=review?'strong neg':'small';
 const head=tag('tr');head.append(tag('th','Суммы относительно начала координат'));
 D.R.forEach(k=>head.append(tag('th',name(k)+' · '+unit(k))));
 $('bhead').replaceChildren(head);$('brows').replaceChildren();
 const titles=['Внешние воздействия','Опоры','Невязка','Допуск'];
 group.balance.forEach((v,i)=>{
   const row=tag('tr');row.append(tag('td',titles[i]));
   v.forEach((n,j)=>{
      const value=n==null?'—':num(+n.toPrecision(8),i!==3);
      const cell=tag('td',value);
      if(i===2&&group.balance[3][j]!=null&&Math.abs(n)>group.balance[3][j])cell.className='neg strong';
      row.append(cell);
   });
   $('brows').append(row);
 });
}
function goToLoad(gid,kind,no){
 $('mode').value='case';newMode();$('variant').value=gid;newVariant();
 const target=group[kind].filter(r=>r[0]===no);
 if(!target.length)return;
 $('kind').value=kind;newKind();
 const first=target.reduce((r,q)=>Math.abs(at(q)??0)>Math.abs(at(r)??0)?q:r);
 choose(first);$('home').onclick();$('fig').scrollIntoView?.({block:'start'});
}
let loadPage=0;
function showLoads(){
 if(!D.loads.length)return;
 const filter=+$('loadSelect').value;
 const all=filter?D.loads.filter(r=>r[1]===filter):D.loads;
 const count=Math.ceil(all.length/pageSize);
 loadPage=Math.max(0,Math.min(loadPage,count-1));
 $('loadRows').replaceChildren();
 const round=n=>num(+n.toPrecision(8),true);
 for(const [id,gid,obj,no,code,kind,sys,dir,start,end,u,ref] of all.slice(loadPage*pageSize,(loadPage+1)*pageSize)){
   const row=tag('tr'),target=tag('td'),tab=code===0?'u':'f';
   const g=D.groups.find(a=>a.mode==='case'&&a.id===gid);
   const b=tag('button',obj+' '+no);
   b.disabled=!g||!g[tab].some(r=>r[0]===no);
   b.onclick=()=>goToLoad(gid,tab,no);target.append(b);
   const exact=num(start,true)+(end===null?'':' → '+num(end,true));
   const value=tag('td',round(start)+(end===null?'':' → '+round(end)),'strong');
   value.title=exact;
   row.append(tag('td',id),tag('td',gid),target,tag('td',kind),tag('td',sys),tag('td',dir),value,tag('td',u),tag('td',ref),tag('td',code));
   $('loadRows').append(row);
 }
 text('loadInfo',all.length?'Строк '+all.length+' · Страница '+(loadPage+1)+' из '+count:'В этом загружении нет отображаемых записей.');
 $('loadPrev').disabled=loadPage===0;$('loadNext').disabled=loadPage+1>=count;
 $('loadScroll').scrollTop=0;
}
function setupLoads(){
 if(!D.loads.length)return;
 $('loads').hidden=false;$('loadsLink').hidden=false;
 text('loadsLink','Нагрузки · '+D.loads.length);
 $('loadsLink').onclick=()=>$('loads').scrollIntoView?.({block:'start'});
 const list=D.groups.filter(g=>g.mode==='case').sort((a,b)=>a.id-b.id);
 options('loadSelect',[[0,'Все загружения'],...list.map(g=>[g.id,scope(g)])]);
 $('loadSelect').onchange=()=>{loadPage=0;showLoads()};
 $('loadPrev').onclick=()=>{loadPage--;showLoads()};
 $('loadNext').onclick=()=>{loadPage++;showLoads()};
}
function newMode(){
 sets=D.groups.filter(g=>g.mode===$('mode').value).sort((a,b)=>a.id-b.id);
 options('variant',sets.map(g=>[g.id,scope(g)]));$('variant').disabled=sets.length===1;
 newVariant();
}
function newVariant(){
 group=sets.find(g=>g.id===+$('variant').value);
 disps=new Map(group.u.map(r=>[r[0],r]));
 const available=[];
 if(group.u.length)available.push(['u','Перемещения']);
 if(group.f.length)available.push(['f','Усилия']);
 if(group.r?.length)available.push(['r','Реакции опор']);
 if(D.loads.length){$('loadSelect').value=group.mode==='case'?group.id:0;loadPage=0;showLoads()}
 options('kind',available,$('kind').value);$('kind').disabled=available.length===1;
 const info=group.factors?'Коэффициенты РСН по номерам загружений · '+
    group.factors.map((x,i)=>(i+1)+' → '+num(x)).join('  ·  '):
    group.mode==='rsu'?'Для РСУ показаны усилия и состав загружений каждой строки. Единой деформированной схемы для РСУ нет.':'';
 $('subtitle').hidden=!info;text('subtitle',info);
 newKind();
}
function newKind(){
 isR=$('kind').value==='r';isU=isR||$('kind').value==='u';
 keys=isR?D.R:isU?D.U:D.F;base=isU?1:2;values=isR?group.r:isU?group.u:group.f;
 renderBalance();
 allById=new Map();
 for(const r of values){if(!allById.has(r[0]))allById.set(r[0],[]);allById.get(r[0]).push(r)}
 const list=keys.filter((k,i)=>values.some(r=>r[base+i]!=null));
 const prev=$('component').value,def=isR?'FZ':isU?'Z':'MY';
 options('component',list.map(k=>[k,name(k)+' · '+unit(k)]),list.includes(prev)?prev:def);
 $('secLabel').hidden=isU||plate;$('groupLabel').hidden=group.mode!=='rsu';
 options('rsuGroup',[['','Все'],...(group.mode==='rsu'?distinct(values,meta+2).filter(Boolean).map(s=>[s,s]):[])]);
 text('searchLabel',isU?'Узел №':'Элемент №');
 text('tableTitle',isR?'Реакции опор в глобальных осях':isU?'Перемещения узлов':(group.mode==='rsu'?'Расчётные сочетания усилий':plate?'Усилия в центрах пластин':'Усилия по сечениям'));
 resetFilters();picked=null;newComponent();
}
function resetFilters(){
 for(const id of ['find','sec','threshold','sign','rsuGroup'])$(id).value='';
 $('order').value='id';
}
function newComponent(){
 key=$('component').value;idx=base+keys.indexOf(key);
 text('peakTitle',name(key)+' · '+unit(key));
 renderHead();filter();
}
function filter(){
 const id=number('find'),sec=number('sec'),s=$('sign').value,th=number('threshold'),gr=$('rsuGroup').value;
 subset=values.filter(r=>{
    const v=at(r);
    return (id===null||r[0]===id)&&(isU||sec===null||sec===r[1])&&(!gr||r[meta+2]===gr)
      &&(th===null||v!=null&&Math.abs(v)>=th)&&(!s||v!=null&&(s==='pos'?v>0:s==='neg'?v<0:v!==0))
 });
 const ord=$('order').value;
 if(ord!=='id')subset.sort((a,b)=>{
    const x=at(a),y=at(b);
    if(x===null||y===null)return (x===null)-(y===null);
    return ord==='a'?Math.abs(y)-Math.abs(x):ord==='d'?y-x:x-y;
 });
 let min,max,abs;
 colored=new Map();
 for(const r of subset){
    const v=at(r);if(v==null)continue;
    if(!min||v<at(min))min=r;
    if(!max||v>at(max))max=r;
    if(!abs||Math.abs(v)>Math.abs(at(abs)))abs=r;
    if(!colored.has(r[0])||Math.abs(v)>Math.abs(colored.get(r[0])))colored.set(r[0],v);
 }
 peaks=[min,max,abs];maxAbs=abs?Math.abs(at(abs)):0;
 if(!subset.includes(picked))picked=abs||subset[0]||null;
 page=0;$('rows').scrollTop=0;
 text('peakCount','Строк в выборке · '+subset.length);
 text('stats',subset.length+' из '+values.length+' строк');
 $('extrema').replaceChildren();
 ['Минимум','Максимум','По модулю'].forEach((label,i)=>{
   const r=peaks[i],b=tag('button');
   b.append(tag('small',label),tag('strong',r?num(at(r),true):'—',r?sign(at(r)):''),tag('small',r?caption(r):'Нет данных'));
   b.disabled=!r;b.onclick=()=>choose(r);$('extrema').append(b);
 });
 update();
}
function choose(r,move=true){
 if(!r)return;
 if(!subset.includes(r)){resetFilters();filter()}
 picked=r;
 if(move)page=Math.max(0,Math.floor(subset.indexOf(r)/pageSize));
 update();
 if(move){
    const active=$('dataRows').children[subset.indexOf(r)%pageSize];
    if(active)$('rows').scrollTop=Math.max(0,active.offsetTop-$('head').offsetHeight-24);
 }
}
function update(){renderRows();inspect();draw()}
function inspect(){
 $('chart').replaceChildren();$('isolate').disabled=!picked;
 if(!picked){
    text('itemTitle','Нет подходящих строк');text('selectedVal','');text('loc','Измените номер или фильтры.');
    text('chartTitle','');text('chartNote','');return;
 }
 const no=picked[0],isRsu=group.mode==='rsu';
 text('itemTitle',isR?'Опора '+no:isU?'Узел '+no:(plate?'Пластина ':'Стержень ')+no);
 text('selectedVal',name(key)+' = '+num(at(picked),true)+' '+unit(key));
 let chart=[];
 if(isU){
    const p=nodes.get(no).slice(1),restr=D.fixed[no];
    const rowsKey=isR?'r':'u',other=sets.filter(g=>g[rowsKey]?.length);
    text('loc','X, Y, Z · '+p.map(v=>num(v)).join(' / ')+' '+un.g+(restr?' · Связи '+restr.join(', '):''));
    for(const g of other){
      const r=g[rowsKey].find(v=>v[0]===no);if(!r||at(r)==null)continue;
      chart.push({label:(g.mode==='rsn'?'РСН ':'ЗГ ')+g.id,x:at(r),title:g.name,r,g});
    }
    text('chartTitle',name(key)+' по '+(group.mode==='case'?'загружениям':'сочетаниям')+' · '+unit(key));
    text('chartNote','Строка переключает вариант для этого узла.');
 }else{
    const [,t,a,b]=bars.get(no),A=nodes.get(a),B=nodes.get(b);
    const length=Math.hypot(A[1]-B[1],A[2]-B[2],A[3]-B[3]);
    const stiff=D.assigned[no],ends=D.releases[no]||[],angle=D.angles[no];
    const loc=plate?'КЭ 11 · Узлы '+bars.get(no).slice(2).join(', ')+' · Центр C':
        'КЭ '+t+' · Узлы '+a+' → '+b+' · '+num(+length.toPrecision(7))+' '+un.g;
    const rel=ends.length?(ends.length===1?' · Шарнир My в узле ':' · Шарниры My в узлах ')+ends.map(end=>end===1?a:b).join(', '):'';
    const extra=(angle?' · Поворот '+num(angle,true)+'°':'')+(D.counts[no]?' · Сечений '+D.counts[no]:'');
    text('loc',loc+extra+rel+
      (stiff?' · Жёсткость № '+stiff:'')+(isRsu?' · Загружения '+picked[meta+1]:''));
    if(stiff&&D.sections[stiff]){
       const more=tag('details');more.append(tag('summary','Параметры жёсткости'),tag('small',D.sections[stiff]));$('loc').append(more);
    }
    if(plate&&!isRsu){
      for(const g of sets){
       const r=g.f.find(v=>v[0]===no);if(!r||at(r)==null)continue;
       chart.push({label:(g.mode==='rsn'?'РСН ':'ЗГ ')+g.id,x:at(r),title:g.name,r,g});
      }
    }else for(const r of allById.get(no)){
       if(at(r)==null)continue;
       chart.push({label:(plate?'Центр':'Сеч. '+r[1])+(isRsu?' · № '+r[meta]:''),x:at(r),title:isRsu?'Загружения '+r[meta+1]:'',r,g:group});
    }
    text('chartTitle',name(key)+(plate?' · Центр пластины · ':' · Все сечения · ')+unit(key));
    text('chartNote',plate?'В центре каждой пластины показано табличное значение без сглаживания.':'Отдельные значения по номерам сечений. Расстояния вдоль стержня в CSV не заданы. Выбор скрытой строки снимает фильтры.');
 }
 const largest=chart.reduce((v,r)=>Math.max(v,Math.abs(r.x)),0)||1;
 for(const {label,x,title,r,g} of chart){
    const b=tag('button',null,r===picked?'active':''),track=tag('span',null,'track'),bar=tag('span',null,'bar '+sign(x));
    const pct=50*x/largest;
    bar.style.width=Math.abs(pct)+'%';bar.style.left=(50+Math.min(pct,0))+'%';track.append(bar);
    b.title=title;b.append(tag('span',label),track,tag('strong',num(x,true),sign(x)));
    b.onclick=()=>{if(group!==g){$('variant').value=g.id;newVariant()}choose(r)};
    $('chart').append(b);
 }
}
function renderHead(){
 const tr=tag('tr');
 const names=isU?['Узел']:['Элемент',plate?'Точка':'Сеч.'];
 for(const label of names)tr.append(tag('th',label));
 keys.forEach((k,i)=>{
   const th=tag('th',null,k===key?'focus':''),b=tag('button',name(k));b.title='Показать '+name(k);
   b.disabled=!values.some(r=>r[base+i]!=null);
   b.onclick=()=>{$('component').value=k;newComponent()};
   th.append(b,tag('small',unit(k)));tr.append(th);
 });
 if(group.mode==='rsu')for(const title of ['Строка','Загружения','Группа','КРТ','СТ','КС'])tr.append(tag('th',title));
 $('head').replaceChildren(tr);
}
function renderRows(){
 const cnt=Math.ceil(subset.length/pageSize),tbody=$('dataRows');tbody.replaceChildren();
 page=Math.max(0,Math.min(page,cnt-1));
 for(const r of subset.slice(page*pageSize,(page+1)*pageSize)){
   const tr=tag('tr',null,'click'+(picked===r?' active':''));tr.tabIndex=0;
   r.forEach((v,i)=>{
      const isValue=i>=base&&i<base+keys.length;
      tr.append(tag('td',isValue?num(v,true):v,i===idx?'focus '+sign(v):''));
   });
   tr.onclick=()=>choose(r,false);
   tr.onkeydown=e=>{if(e.key==='Enter'||e.key===' '){e.preventDefault();choose(r,false)}};
   tbody.append(tr);
 }
 text('pager',cnt?'Страница '+(page+1)+' из '+cnt:'Нет данных для этих фильтров');
 $('prev').disabled=!page;$('next').disabled=page+1>=cnt;
}
function draw(){
 const w=canvas.clientWidth,h=canvas.clientHeight;if(!w||!h)return;
 const d=Math.min(3,window.devicePixelRatio||1);
 canvas.width=Math.round(w*d);canvas.height=Math.round(h*d);ctx.setTransform(d,0,0,d,0,0);
 const view=$('projection').value,az=+$('az').value*Math.PI/180,tilt=+$('tilt').value*Math.PI/180;
 const c=Math.cos(az),s=Math.sin(az),st=Math.sin(tilt),ct=Math.cos(tilt);
 function project(x,y,z){
    if(view==='XZ')return [x,-z,y];
    if(view==='YZ')return [y,-z,-x];
    if(view==='XY')return [x,-y,-z];
    const v=-s*x+c*y;
    return [c*x+s*y,-ct*z-st*v,ct*v-st*z];
 }
 const orig=new Map(),deltas=new Map(),bounds=[Infinity,-Infinity,Infinity,-Infinity];
 function add([x,y]){bounds[0]=Math.min(bounds[0],x);bounds[1]=Math.max(bounds[1],x);
    bounds[2]=Math.min(bounds[2],y);bounds[3]=Math.max(bounds[3],y)}
 let maxMove=0;
 for(const [id,x,y,z] of D.nodes){
    const p=project(x,y,z);orig.set(id,p);add(p);
    const r=disps.get(id);
    if(!r||!un.ratio||r.slice(1,4).some(v=>v==null))continue;
    const dx=r[1]*un.ratio,dy=r[2]*un.ratio,dz=r[3]*un.ratio;
    deltas.set(id,project(dx,dy,dz));maxMove=Math.max(maxMove,Math.hypot(dx,dy,dz));
 }
 const can=deltas.size===nodes.size,show=can&&$('deformed').checked;
 $('deformed').disabled=!can;$('scale').disabled=$('auto').disabled=!show;
 const span=Math.max(bounds[1]-bounds[0],bounds[3]-bounds[2])||1;
 const auto=maxMove?+(0.075*span/maxMove).toPrecision(3):1;
 const manual=number('scale'),mult=manual>0&&manual<=1e100?manual:auto;
 $('scale').placeholder='Авто';
 const moved=new Map();
 if(show)for(const [id,p] of orig){const q=p.map((v,i)=>v+deltas.get(id)[i]*mult);add(q);moved.set(id,q)}
 const bx=bounds[1]-bounds[0],by=bounds[3]-bounds[2],ox=(bounds[0]+bounds[1])/2,oy=(bounds[2]+bounds[3])/2;
 const inset=w<430?45:55;
 const fit=Math.min((w-85-inset)/(bx||1e-22),(h-84)/(by||1e-22))*camera.zoom;
 function point(p){return [(w+inset)/2+(p[0]-ox)*fit+camera.x,h/2+(p[1]-oy)*fit+camera.y,p[2]]}
 screens=new Map();for(const [id,p] of (show?moved:orig))screens.set(id,point(p));
 const byDepth=[...D.bars].sort((a,b)=>screens.get(b[2])[2]+screens.get(b[3])[2]-screens.get(a[2])[2]-screens.get(a[3])[2]);
 function line(a,b,color,width){ctx.beginPath();ctx.moveTo(a[0],a[1]);ctx.lineTo(b[0],b[1]);ctx.strokeStyle=color;ctx.lineWidth=width;ctx.stroke()}
 function dot(p,r,color,outline){
    ctx.beginPath();ctx.arc(p[0],p[1],r,0,Math.PI*2);ctx.fillStyle=color;ctx.fill();
    if(outline){ctx.strokeStyle=outline;ctx.lineWidth=1.6;ctx.stroke()}
 }
 function shade(id){
    if(!colored.has(id))return '#cad4dd';
    const v=colored.get(id);
    if(v===0)return '#71869b';
    return v>0?'rgba(0,115,106,'+(.5+.5*Math.abs(v)/maxAbs)+')':'rgba(185,65,28,'+(.5+.5*Math.abs(v)/maxAbs)+')';
 }
 function label(x,y,t,col){
    ctx.textAlign='center';ctx.textBaseline='middle';ctx.font='600 12px Segoe UI, sans-serif';
    ctx.strokeStyle='#fbfcfe';ctx.lineWidth=4;ctx.strokeText(t,x,y);ctx.fillStyle=col;ctx.fillText(t,x,y);
 }
 ctx.lineCap='round';
 const thin=D.bars.length>500&&camera.zoom<2,selected=picked&&picked[0],marked=$('labels').checked;
 regions=[];
 if(plate){
   const outline=(points,color,width,fill)=>{
     ctx.beginPath();for(const [x,y] of points)ctx.lineTo(x,y);ctx.closePath();
     if(fill){ctx.fillStyle=fill;ctx.fill()}
     if(width){ctx.strokeStyle=color;ctx.lineWidth=width;ctx.stroke()}
   };
   const mosaic=(points,id)=>{
     const v=colored.get(id);
     const alpha=maxAbs?Math.abs(v)/maxAbs:0;
     ctx.globalAlpha=v==null?1:v===0?.85:.22+.78*Math.sqrt(alpha);
     outline(points,'',0,v==null?'#f0f3f6':v===0?'#d7e1eb':v>0?'#00756a':'#c44c2d');
     ctx.globalAlpha=1;
     regions.push([id,points]);
   };
   let selection;
   const projected=cells.map(([id,ids])=>{
      const pts=ids.map(k=>screens.get(k));return [id,ids,pts,mean(pts)]
   }).sort((a,b)=>b[3][2]-a[3][2]);
   for(const [id,ids,pts,center] of projected){
     if(isU){
       for(let i=0;i<4;i++)mosaic([pts[i],mean([pts[i],pts[(i+1)%4]]),center,mean([pts[i],pts[(i+3)%4]])],ids[i]);
     }else{
       mosaic(pts,id);
       if(id===selected)selection=pts;
     }
     outline(pts,'#4e6378',thin?.65:1.2);
   }
   if(show&&view!=='XY'){
     ctx.setLineDash([5,4]);
     for(const [,ids] of cells)outline(ids.map(k=>point(orig.get(k))),'#70859c',1);
     ctx.setLineDash([]);
   }
   if(selection){outline(selection,'white',5);outline(selection,'#1460bf',3)}
   if(isU){
     for(const [id,p] of screens){
       if(D.fixed[id]){
         ctx.fillStyle='#fff';ctx.fillRect(p[0]-6,p[1]-6,12,12);
         ctx.strokeStyle='#40586a';ctx.lineWidth=1.5;ctx.strokeRect(p[0]-6,p[1]-6,12,12);
       }
       if(id===selected)dot(p,9,'#1460bf');
       dot(p,thin?2:4,shade(id),'white');
       if(marked||id===selected)label(p[0]+10,p[1]-11,id,id===selected?'#114da0':'#29465f');
     }
   }else{
     for(const [id,,,p] of projected){
       if(marked||id===selected)label(p[0],p[1],id,id===selected?'#114da0':'#29465f');
     }
   }
 }else{
 if(show){
    ctx.setLineDash([6,5]);
    for(const [,type,a,b] of byDepth)line(point(orig.get(a)),point(orig.get(b)),'#7c8fa6',1.8);
    ctx.setLineDash([]);
 }
 screenBars=[];

 for(const [id,type,a,b] of byDepth){
    const p=screens.get(a),q=screens.get(b);
    screenBars.push([id,p,q]);
    line(p,q,isU?'#617993':shade(id),thin?1.7:isU?3:5);
 }
   if(!isU&&selected){
    const [,t,a,b]=bars.get(selected),p=screens.get(a),q=screens.get(b);
    line(p,q,'#1460bf',10);line(p,q,'white',7);line(p,q,shade(selected),4.5);
 }
 for(const [k,ends] of Object.entries(D.releases)){
   const [,t,a,b]=bars.get(+k),p=screens.get(a),q=screens.get(b);
   const length=Math.hypot(p[0]-q[0],p[1]-q[1]);
   if(length<20)continue;
   for(const end of ends){
     const t=Math.min(.25,14/length),f=end===1?t:1-t;
     dot([p[0]+(q[0]-p[0])*f,p[1]+(q[1]-p[1])*f],4.6,'#fff','#152d46');
   }
 }
 const ordered=[...screens].sort((a,b)=>b[1][2]-a[1][2]);
 for(const [id,p] of ordered){
    if(D.fixed[id]){
       ctx.fillStyle='#fbfcfe';ctx.fillRect(p[0]-7,p[1]-7,14,14);
       ctx.strokeStyle='#40586a';ctx.lineWidth=1.8;ctx.strokeRect(p[0]-7,p[1]-7,14,14);
    }
    dot(p,thin?2:isU?5:3,isU?shade(id):'#425d75',thin?null:'#fff');
 }
 if(isU&&selected){
    const p=screens.get(selected);dot(p,10,'#1460bf');dot(p,6,shade(selected),'white');
 }
 if(isU){
    for(const [id,p] of ordered)if(marked||id===selected)label(p[0]+11,p[1]-14,id,id===selected?'#114da0':'#29465f');
 }else{
    for(const [id,p,q] of screenBars)if(marked||id===selected)label((p[0]+q[0])/2+7,(p[1]+q[1])/2-11,id,id===selected?'#114da0':'#29465f');
 }
 }
 const origin=[42,h-41];
 for(const [axis,x,y,z,color] of [['X',1,0,0,'#ac4528'],['Y',0,1,0,'#007366'],['Z',0,0,1,'#305db2']]){
    const [dx,dy]=project(x,y,z);if(Math.hypot(dx,dy)<.1)continue;
    line(origin,[origin[0]+22*dx,origin[1]+22*dy],color,2);
    label(origin[0]+33*dx,origin[1]+33*dy,axis,color);
 }
 text('legend',(isU?'Цвет узла · ':plate?'Цвет пластины · ':'Цвет стержня · ')+name(key));
 if(plate){
   const desc=isU?'Цвет четверти ячейки соответствует ближайшему узлу. ':'Цвет ячейки соответствует её центру C. ';
   text('explain',desc+(show?'Перемещения ×'+num(mult)+'. ':'Исходная сетка. ')+
       (view==='XY'?'Для показа смещений по Z выберите 3D.':show?'Пунктиром показана исходная сетка.':''));
 }else text('explain',show?'Перемещения ×'+num(mult)+'. Пунктиром показана исходная геометрия. Прямые соединяют смещённые узлы и не описывают изгиб между ними.':
   !can?'Исходная геометрия. Для смещённой схемы нужны полные X, Y, Z и известные единицы перемещений и координат.':'Исходная геометрия без смещений.');
}
function hit(x,y){
 let id,dist=14;
 if(plate){
   for(const [k,poly] of regions){
     if(!allById.has(k))continue;
     let inside=false;
     for(let i=0,j=poly.length-1;i<poly.length;j=i++){
       const [a,b]=poly[i],[c,d]=poly[j];
       if((b>y)!==(d>y)&&x<(c-a)*(y-b)/(d-b)+a)inside=!inside;
     }
     if(inside)id=k;
   }
 }
 if(isU){
   for(const [k,p] of screens){
     const n=Math.hypot(x-p[0],y-p[1]);if(n<=dist&&allById.has(k)){id=k;dist=n}
   }
 }else if(!plate){
   for(const [k,p,q] of screenBars){
     const dx=q[0]-p[0],dy=q[1]-p[1];
     const t=Math.max(0,Math.min(1,((x-p[0])*dx+(y-p[1])*dy)/(dx*dx+dy*dy||1)));
     const n=Math.hypot(x-p[0]-t*dx,y-p[1]-t*dy);
     if(n<=dist&&allById.has(k)){id=k;dist=n}
   }
 }
 if(id){
   const rows=subset.filter(r=>r[0]===id);
   const options=rows.length?rows:allById.get(id);
   choose(options.reduce((a,b)=>Math.abs(at(b)??0)>Math.abs(at(a)??0)?b:a));
 }
}
let drag=null;
canvas.onpointerdown=e=>{
 if(e.button!==0)return;
 canvas.setPointerCapture(e.pointerId);drag={x:e.clientX,y:e.clientY,a:camera.x,b:camera.y};
};
canvas.onpointermove=e=>{if(drag){
 camera.x=drag.a+e.clientX-drag.x;camera.y=drag.b+e.clientY-drag.y;draw()
}};
canvas.onpointercancel=()=>drag=null;
canvas.onpointerup=e=>{
 if(!drag)return;
 const box=canvas.getBoundingClientRect();
 if(Math.hypot(e.clientX-drag.x,e.clientY-drag.y)<4)hit(e.clientX-box.left,e.clientY-box.top);
 drag=null;
};
function zoom(factor,x=0,y=0){
 const z=Math.min(80,Math.max(.25,camera.zoom*factor)),t=z/camera.zoom;
 camera={x:x+(camera.x-x)*t,y:y+(camera.y-y)*t,zoom:z};draw()
}
canvas.onwheel=e=>{e.preventDefault();zoom(e.deltaY<0?1.2:1/1.2,e.offsetX-canvas.clientWidth/2,e.offsetY-canvas.clientHeight/2)};
$('plus').onclick=()=>zoom(1.3);$('minus').onclick=()=>zoom(1/1.3);
$('home').onclick=()=>{camera={zoom:1,x:0,y:0};draw()};
if(plate)options('projection',[['XY','XY'],['3D','3D']]);
$('projection').value=D.label===5?'3D':plate?'XY':'XZ';
$('projection').onchange=()=>{$('orbit').hidden=$('projection').value!=='3D';$('home').onclick()};
$('orbit').hidden=D.label!==5;
$('labels').checked=D.nodes.length<=80;
for(const id of ['az','tilt','scale','deformed','labels'])$(id).oninput=draw;
$('auto').onclick=()=>{$('scale').value='';$('deformed').checked=true;draw()};
$('mode').onchange=newMode;$('variant').onchange=newVariant;$('kind').onchange=newKind;
$('component').onchange=newComponent;
for(const id of ['find','sec','threshold','sign','order','rsuGroup'])$(id).oninput=filter;
$('reset').onclick=()=>{resetFilters();filter()};
$('isolate').onclick=()=>{if(picked){const n=picked[0];resetFilters();$('find').value=n;filter()}};
for(const [id,delta] of [['prev',-1],['next',1]])$(id).onclick=()=>{page+=delta;renderRows();$('rows').scrollTop=0};
text('title',D.title);document.title=D.title+' · ЛИРА-САПР 2024';
text('meta','Схема '+D.label+'  /  Узлы '+nodes.size+(plate?'  /  Пластины ':'  /  Стержни ')+bars.size+'  /  Загружения '+D.groups.filter(g=>g.mode==='case').length);
if(D.warnings.length){$('warn').hidden=false;text('warn',D.warnings.join(' '))}
text('unitNote','Координаты — '+un.g+', линейные перемещения — '+un.d+(plate?', Qx и Qy — '+un.pq+', моменты пластин — '+un.pm:', силы — '+un.f+', моменты — '+un.m)+'. Единицы по model.json на момент выгрузки.');
text('check',D.check?'Проверка из check.json — '+D.check.status+'. Расхождения РСН / РСУ — '+num(D.check.delta)+' / '+num(D.check.deltaRsu)+'.':'Файл check.json отсутствует.');
options('mode',Object.entries(modes).filter(([k])=>D.groups.some(g=>g.mode===k)));
$('hingeLegend').hidden=!Object.keys(D.releases).length;
setupLoads();newMode();new ResizeObserver(draw).observe(canvas);
"""


def document(data):
    payload = (json.dumps(data, ensure_ascii=False, allow_nan=False, separators=(",", ":"))
               .replace("<", r"\u003c").replace(">", r"\u003e").replace("&", r"\u0026")
               .replace("\u2028", r"\u2028").replace("\u2029", r"\u2029"))
    sha = base64.b64encode(hashlib.sha256(JS.encode("utf-8")).digest()).decode("ascii")
    return PAGE.replace("@@HASH@@", sha).replace("@@JS@@", JS).replace("@@DATA@@", payload)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path, help="Каталог model.json и CSV")
    parser.add_argument("out", type=Path, help="Новый HTML-файл")
    args = parser.parse_args()
    if args.out.suffix.lower() not in (".html", ".htm"):
        parser.error("Укажите расширение .html")
    try:
        if args.out.exists():
            raise FileExistsError
        data = load(args.folder)
        page = document(data)
        with args.out.open("x", encoding="utf-8", newline="\n") as out:
            out.write(page)
    except FileExistsError:
        parser.error("Файл уже существует. Выберите новое имя.")
    except (ValueError, KeyError, TypeError, IndexError, OSError, csv.Error) as err:
        parser.error(str(err))
    print(json.dumps({"file": str(args.out), "nodes": len(data["nodes"]),
                      "elements": len(data["bars"]), "groups": len(data["groups"]),
                      "warnings": data["warnings"]}, ensure_ascii=True))


if __name__ == "__main__":
    main()
