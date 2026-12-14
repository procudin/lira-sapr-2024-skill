"""Проверка суперпозиции РСН и полноты РСУ на стержнях КЭ 10 или плитах КЭ 11.

python check_rsn.py plan.json <каталог CSV>
Сопоставление по явным номерам в строках. Группировка и имена не используются.
Все вычисления идут в единицах самих таблиц. Нормативный подбор РСУ не повторяется.
"""
import csv
import json
import math
import re
import sys
from pathlib import Path
from loadplan import parse, read, validate

U = "X Y Z UX UY UZ W".split()
F = "N MX MY QZ MZ QY RY RZ BW TW".split()
P = "NX NY NZ TXY TXZ MX MY MXY QX QY RZ".split()


def integer(raw, minimum=1):
    if not re.fullmatch(r"[0-9]+", str(raw)) or int(raw) < minimum:
        raise ValueError(f"Недопустимый номер {raw!r}")
    return int(raw)


def number(raw):
    if isinstance(raw, bool):
        raise ValueError("Логическое значение вместо числа")
    value = float(raw)
    if not math.isfinite(value):
        raise ValueError(f"Недопустимое число {raw!r}")
    return value


def included_cases(text, cases):
    """ЛИРА сокращает идущие подряд номера, например «1...4 7»."""
    ids = []
    for token in text.split():
        match = re.fullmatch(r"(-?)([0-9]+)(?:\.\.\.(-?)([0-9]+))?", token)
        if not match:
            raise ValueError(f"Недопустимый номер РСУ {token}")
        sign = -1 if match[1] else 1
        first, last = integer(match[2]), integer(match[4] or match[2])
        if (match[3] and sign == 1) or not (0 <= last - first < len(cases)):
            raise ValueError(f"Недопустимый диапазон загружений {token}")
        ids.extend(sign * j for j in range(first, last + 1))
    unique = {abs(j) for j in ids}
    if not ids or not unique <= set(cases) or len(unique) != len(ids):
        raise ValueError(f"Проверьте номера загружений РСУ {ids}")
    return ids


def read_table(folder, kind, cases, combos, force_fields=F):
    target = 2 if force_fields is P and kind not in (5,23) else 1
    paths = list(folder.glob(f"*.{kind}_{target}.full.csv"))
    if len(paths) != 1:
        raise ValueError(f"Ожидается одна таблица *.{kind}_{target}.full.csv, найдено {len(paths)}")
    path = paths[0]
    fields = U if kind in (5, 23) else force_fields
    data = {}
    with path.open(encoding="utf-8-sig", newline="") as stream:
        reader = csv.reader(stream, delimiter=";", strict=True)
        header = [s.strip().upper() for s in next(reader, [])]
        if not header:
            raise ValueError(f"{path.name} пуст")
        for raw in reader:
            if not raw or not any(x.strip() for x in raw):
                continue
            try:
                row = dict(zip(header, (s.strip() for s in raw)))
                integer(row["ID"])
                if re.fullmatch(r"\d+-S", row["CODE"]):
                    continue
                sup = integer(row["СУПЭЛЕМ"], 0)
                if fields is U:
                    point = (sup, integer(row["УЗЕЛ"]))
                elif fields is P:
                    if kind != 8 and row["ТИП ЭЛЕМ"] != "11":
                        raise ValueError("Нужны четырёхузловые элементы плиты КЭ 11")
                    if row["УЗЕЛ"] not in ("C", "С"):
                        raise ValueError("Ожидаются значения в центрах пластин")
                    point = (sup, integer(row["ЭЛЕМ"]), 1)
                else:
                    if kind != 8 and row["КОЭ/ТИП КЭ"].rsplit("/", 1)[-1].strip() != "10":
                        raise ValueError("Проверка поддерживает только рамы КЭ 10")
                    point = (sup, integer(row["ЭЛЕМ"]), integer(row["НС" if kind == 8 else "СЕЧ"]))
                values = tuple(number(row[k]) for k in fields)
                if kind == 8:
                    # Code у РСУ пуст. В сечении может быть несколько критериев.
                    ids = included_cases(row["ЗАГРУЖЕНИЯ"], cases)
                    integer(row["КРТ"])
                    if not row["Г"]:
                        raise ValueError("Отсутствует группа РСУ")
                    data.setdefault(point, []).append((integer(row["ID"]), ids, integer(row["СТ"]), values))
                    continue
                if kind in (5, 6):
                    group = integer(row["ЗАГР"])
                    if group not in cases:
                        raise ValueError(f"В плане нет загружения {group}")
                else:
                    # В таблице 58 имя третьего столбца пустое, подпись начинается с номера.
                    group = integer(raw[2].split()[0])
                    if group > len(combos):
                        raise ValueError(f"В плане нет РСН {group}")
                if group in data.setdefault(point, {}):
                    raise ValueError(f"Повтор строки для {point}, номер {group}")
                data[point][group] = values
            except (KeyError, ValueError, IndexError) as err:
                raise ValueError(f"{path.name}, строка {reader.line_num}. {err}") from err
    if not data:
        raise ValueError(f"{path.name} не содержит данных")
    return data


def step(v, places, kind):
    # ЛИРА может отсекать цифры, поэтому учитываем полную единицу последнего
    # разряда каждого слагаемого и результата. Для 0 и 0.0 не берём шаг 1 и 0.1.
    # В таблице 6 есть отдельная позиция для единиц. В 5/23 целая часть
    # отнимает позиции у дробной. В 8/58 числа <1 получают ещё одну цифру.
    width = max(0, math.floor(math.log10(abs(v)))+1) if v else 0
    if kind == 6:
        width = max(0, width - 1)
    if kind in (8, 58):
        width -= 1
    return 10.0 ** (width - places)


def coefficient_table(folder, kind):
    paths = sorted(folder.glob(f"*.{kind}_1.csv"))
    if not paths:
        raise ValueError(f"Нет сопутствующей таблицы коэффициентов {kind}")
    if kind == 48 and len(paths) != 1:
        raise ValueError("Для сверки требуется одна таблица 48")
    tables = []
    for path in paths:
        with path.open(encoding="utf-8-sig", newline="") as stream:
            rows = [r for r in csv.reader(stream, delimiter=";") if r and r[0].isdigit()]
        if rows and tables and rows != tables[0]:
            raise ValueError(f"Несколько различных таблиц коэффициентов {kind}")
        if rows:
            tables.append(rows)
    if not tables:
        raise ValueError(f"Пуста таблица {kind}")
    return tables[0]


def grouped_matrix(rows, cases, n):
    # Таблица 39 выводится группами до шести сочетаний между разделителями -R.
    expected = list(range(1, n + 1))
    groups = []
    current = None
    ids = []
    for row in rows:
        if row[1].strip() == "-R":
            current = None
            continue
        if row[2].strip().startswith("N "):
            col_ids = [integer(x.strip()) for x in row[4:] if x.strip()]
            if not col_ids:
                raise ValueError("Нет заголовка блока РСН")
            current = []
            groups.append((col_ids, current))
            ids.extend(col_ids)
        elif current is None:
            raise ValueError("Входная таблица РСН содержит строку вне блока")
        else:
            current.append(row)
    if ids != expected or any(len(block) != len(cases) for _,block in groups):
        raise ValueError("Не совпадают размер или номера блоков РСН в таблице 39")
    for cols, block in groups:
        for idx,r in enumerate(block):
            if integer(r[2]) != idx+1 or len([v for v in r[4:] if v.strip()]) != len(cols):
                raise ValueError(f"Изменилась строка РСН для загружения {idx+1}")
            yield idx, r, cols


def check_factors(plan, folder, report):
    kinds = {"P":"Постоянная", "Pl":"Длительная", "Pl1":"Длительная",
             "Pt":"Кратковременная", "Pt1":"Кратковременная", "Pt2":"Кратковременная"}
    cases = plan["cases"]
    def equal(x, y):
        return math.isclose(number(x), number(y), rel_tol=1e-6, abs_tol=1e-8)
    if plan.get("rsu"):
        rows = coefficient_table(folder, 48)
        if len(rows) != len(cases) or len(plan["rsu"]) != len(cases):
            raise ValueError("Число строк таблицы 48 не соответствует плану")
        for idx,(r,c,setting) in enumerate(zip(rows,cases,plan["rsu"]),1):
            if (integer(r[2]) != idx or integer(setting["case"]) != idx
                or r[3].strip().casefold() != c["name"].casefold()
                or r[4].split()[0] != kinds[setting["kind"]]
                or int(r[7]) != setting.get("group",0)
                or r[6].strip() not in (("+/-", "±") if setting.get("sign",0) else ("+",))
                or not equal(r[9],setting["gamma"]) or not equal(r[10],setting["long"])
                or not all(equal(r[j+11],x) for j,x in enumerate(setting["factors"]))):
                raise ValueError(f"Не совпадают вид или коэффициенты РСУ в таблице 48 для загружения {idx}")
        report["counts"]["rsu_inputs_checked"] = len(rows)
    if plan.get("rsn"):
        rows=coefficient_table(folder, 39)
        for idx, r, col_ids in grouped_matrix(rows, cases, len(plan["rsn"])):
            if plan.get("rsu") and r[3].split("(")[-1].strip(" )") != plan["rsu"][idx]["kind"]:
                raise ValueError(f"Изменён вид загружения {idx+1} в таблице 39")
            for j, col_id in enumerate(col_ids):
                if not equal(r[4+j], plan["rsn"][col_id-1]["factors"][idx]):
                    raise ValueError(f"Изменился коэффициент РСН {col_id} для загружения {idx+1}")
        report["counts"]["rsn_factors_checked"] = len(cases)*len(plan["rsn"])


def verify_rsu(point, records, base, plan, report, fields):
    # Пересчитываем результат ИМЕННО выбранного ЛИРОЙ набора по номеру
    # столбца СТ и знакам в ЗАГРУЖЕНИЯХ. Не воспроизводим поиск экстремума.
    counts = report["counts"]
    settings = {row["case"]: row for row in plan["rsu"]}
    maxima = report["max_abs"]["rsu"]
    for row_id, ids, column, values in records:
        if column > 5:
            raise ValueError(f"Для строки РСУ {row_id} не задан столбец {column}")
        groups, weights = set(), {}
        for j in ids:
            cfg = settings[abs(j)]
            group = cfg.get("group", 0)
            if group and group in groups:
                raise ValueError(f"В строке РСУ {row_id} нарушено взаимоисключение группы {group}")
            groups.add(group)
            if j < 0 and not cfg.get("sign"):
                raise ValueError(f"Для загружения {abs(j)} не задана перемена знака")
            weights[abs(j)] = (-1 if j < 0 else 1) * number(cfg["factors"][column-1])
        for i, key in enumerate(fields):
            terms = [(w, base[j][i]) for j, w in weights.items()]
            expected = number(math.fsum(w * v for w, v in terms))
            value = values[i]
            delta = number(abs(expected - value))
            # В этой выгрузке силы РСУ имеют пять значащих цифр.
            limit = math.fsum(abs(w) * step(v, 6, 6) for w, v in terms) + step(value, 4, 8) + 1e-12
            counts["rsu_comparisons"] += 1
            maxima[key] = max(maxima[key], float(f"{delta:.10g}"))
            if delta > limit:
                counts["rsu_mismatches"] += 1
                report["errors"].append(dict(rsu_row=row_id, point=point, component=key,
                                             expected=expected, actual=value, delta=delta,
                                             tolerance=limit))


def verify_model(model, blocks, report):
    """Сверка с фактическим входом решателя, независимо от происхождения снимка COM."""
    if not model or not all(k in model for k in ("nodes","elements","systemLabel")):
        return
    def rows(k):
        return [r.split() for r in blocks.get(k,"").split("/") if r.strip()]

    tag = re.search(r"(?:^|(?<=/))\s*2\s*;\s*(\d+)\s*/",blocks[0])
    if not tag or int(tag[1]) != model["systemLabel"]:
        raise ValueError("Разные признаки схемы в модели и файле расчёта")
    if model.get("units",{}).get("geometry",0)!=0:
        raise ValueError("Сверка геометрии требует координат в метрах")
    xyz = rows(4)
    if len(xyz)!=len(model["nodes"]):
        raise ValueError("Разное число узлов в снимке и входе решателя")
    for pos,(p,node) in enumerate(zip(xyz,model["nodes"]),1):
        if (len(p)!=3 or len(node)!=4 or pos!=integer(node[0]) or
                any(not math.isclose(number(x),number(y),abs_tol=5.1e-6,rel_tol=0) for x,y in zip(p,node[1:]))):
            raise ValueError(f"Другие координаты узла {pos} во входе решателя")
    members=rows(1)
    if len(members)!=len(model["elements"]):
        raise ValueError("Разное число КЭ в снимке и входе решателя")
    assignments={integer(r[0]):integer(r[1]) for r in model.get("assignments",[])}
    for pos,(member,el) in enumerate(zip(members,model["elements"]),1):
        link=[integer(n.strip()) for n in str(el[2]).split(",")]
        if (len(member)!=len(link)+2 or pos!=integer(el[0]) or integer(member[0])!=integer(el[1]) or
                [integer(n) for n in member[2:]]!=link or
                (assignments and integer(member[1])!=assignments.get(pos))):
            raise ValueError(f"Другая топология или номер жёсткости КЭ {pos} во входе решателя")
    if "restraints" in model:
        supports=sorted((integer(r[0]),j) for r in model["restraints"]
                        for j,f in enumerate(r[1:],1) if f not in ("",None,0,"0"))
        locked=sorted((integer(r[0]),integer(v)) for r in rows(5) for v in r[1:])
        if supports!=locked:
            raise ValueError("Не совпадают связи узлов в снимке и входе решателя")
    report["geometry"]={"status":"ok","nodes":len(xyz),"elements":len(members),
                        "assignments":len(assignments),"restraints":"restraints" in model}


def solver_geometry(blocks):
    """Номера узлов и КЭ во входе решателя определяет порядок строк."""
    def rows(k):
        return [r.split() for r in blocks[k].split("/") if r.strip()]

    tag = re.search(r"(?:^|(?<=/))\s*2\s*;\s*(\d+)\s*/", blocks[0])
    if not tag or int(tag[1]) not in (2, 3, 5):
        raise ValueError("Нет поддерживаемого признака схемы в файле расчёта")
    label = int(tag[1])
    nodes = {i: list(map(number, r)) for i, r in enumerate(rows(4), 1)}
    if not nodes or any(len(row) != 3 for row in nodes.values()):
        raise ValueError("Неполные координаты входной схемы")
    bars = {}
    kind, length = (11, 4) if label == 3 else (10, 2)
    for i, row in enumerate(rows(1), 1):
        ids = list(map(integer, row[2:]))
        if (integer(row[0]) != kind or len(ids) != length or len(set(ids)) != length
                or any(n not in nodes for n in ids)):
            raise ValueError(f"Недопустимый тип или узлы КЭ {i} во входной схеме")
        bars[i] = [kind, *ids]
    if not bars:
        raise ValueError("Во входной схеме отсутствуют элементы")
    return nodes, bars, label


def input_sections(header, elements):
    """Число сечений КЭ 10 для выгрузок без снимка таблицы 22."""
    counts = dict.fromkeys(elements, 2)
    match = re.search(r"(?:^|(?<=/))\s*4\s*;([^/]*)/", header)
    if not match:
        return counts
    assigned = set()
    for entry in match[1].split(";"):
        if not entry.strip():
            continue
        count, _, body = entry.partition(":")
        n = integer(count.strip(), 2)
        for token in re.sub(r"\s*-\s*", "-", body.strip()).split():
            span = list(map(integer, token.split("-")))
            if (len(span) > 2 or span[0] > span[-1] or span[-1] > len(elements)):
                raise ValueError("Неизвестный диапазон КЭ в параметрах сечений")
            for eid in range(span[0], span[-1]+1):
                if eid in assigned:
                    raise ValueError(f"Повторное назначение числа сечений для КЭ {eid}")
                assigned.add(eid)
                counts[eid] = n
    return counts


def check_input(plan, folder, report):
    blocks, names, loads, rsu = parse(folder / "input.txt")
    geometry = solver_geometry(blocks)
    expected, settings = validate(plan, geometry)
    if len(settings) != len(rsu):
        raise ValueError("Число строк РСУ в документе 8 отличается от плана")
    for idx, (planned, actual) in enumerate(zip(settings, rsu), 1):
        if len(planned) != len(actual) or any(
                not math.isclose(x, y, rel_tol=0, abs_tol=1e-8) for x, y in zip(planned, actual)):
            raise ValueError(f"Отличаются параметры РСУ в документе 8 для загружения {idx}")
    wanted = {case["id"]: case["name"].casefold() for case in plan["cases"]}
    if wanted != {i: name.casefold() for i, name in names.items()} or set(wanted) != {r[3] for r in loads}:
        raise ValueError("Входной файл решателя содержит другой набор загружений")
    remaining = {}
    for t, k, d, i, v in loads:
        remaining.setdefault((t, k, d, i), []).append(v)
    for t, k, d, i, v in expected:
        candidates = remaining.get((t, k, d, i), [])
        for idx, row in enumerate(candidates):
            if len(v) == len(row) and all(math.isclose(x, y, rel_tol=6e-6, abs_tol=1e-10)
                                          for x, y in zip(v, row)):
                candidates.pop(idx)
                break
        else:
            raise ValueError(f"В файле расчёта не найдена нагрузка из плана, загружение {i}, объект {t}, код {k}, направление {d}")
    if plan["mode"] == "replace" and len(expected) != len(loads):
        raise ValueError("В файле для расчёта остались лишние нагрузки")
    report["counts"].update(planned_loads_checked=len(expected), total_loads=len(loads))
    return blocks, geometry


def verify(plan, folder, report):
    blocks, (nodes, elements, label) = check_input(plan, folder, report)
    check_factors(plan, folder, report)
    cases = [integer(case["id"]) for case in plan["cases"]]
    if not cases or len(set(cases)) != len(cases):
        raise ValueError("Нужны уникальные номера загружений")
    combos = {}
    for i, combination in enumerate(plan.get("rsn", []), 1):
        weights = combination["factors"]
        if not isinstance(weights, list) or len(weights) != len(cases):
            raise ValueError(f"Для РСН {i} требуется {len(cases)} коэффициентов")
        combos[i] = [number(v) for v in weights]
    has_rsu = bool(plan.get("rsu"))
    counts = report["counts"]
    counts.update(cases=len(cases), rsn=len(combos), comparisons=0, mismatches=0)
    model = read(folder / "model.json") if (folder / "model.json").exists() else {}
    verify_model(model,blocks,report)
    force_fields = P if label == 3 else F
    sections = dict.fromkeys(elements, 1) if label == 3 else input_sections(blocks[0], elements)
    if label != 3 and model.get("table22"):
        saved = {integer(i): integer(n, 2) for i, n in model["table22"]}
        if len(saved) != len(model["table22"]) or saved != sections:
            raise ValueError("Число сечений в таблице 22 отличается от параметров решателя")
    if model and "rsn" in model and (combos or model["rsn"]):
        expected = plan.get("rsn", [])
        if len(expected)!=len(model["rsn"]) or any(a["name"]!=b["name"] or len(a["factors"])!=len(b["factors"])
                or any(not math.isclose(x,y,abs_tol=1e-7) for x,y in zip(a["factors"],b["factors"]))
                for a,b in zip(expected,model["rsn"])):
            raise ValueError("Имена или коэффициенты РСН исходной модели отличаются от плана")
    counts.update(zero_limited=0)
    rsu = read_table(folder, 8, cases, combos, force_fields) if has_rsu else {}
    counts.update(rsu_rows=sum(map(len, rsu.values())), rsu_sections=len(rsu))
    counts.update(rsu_comparisons=0, rsu_mismatches=0)
    report["max_abs"]["rsu"] = dict.fromkeys(force_fields, 0.0) if has_rsu else {}
    for key, fields, raw_id, combined_id, places in (
            ("nodes", U, 5, 23, 5), ("sections", force_fields, 6, 58, 6)):
        base = read_table(folder, raw_id, cases, combos, force_fields)
        actual = read_table(folder, combined_id, cases, combos, force_fields) if combos else {}
        points = set(base) | set(actual)
        if key == "sections":
            points.update(rsu)
        if key == "nodes":
            want = {(0, i) for i in nodes}
            if points != want:
                raise ValueError(f"Неполный набор узлов, разность множеств {sorted(points ^ want)[:8]}")
        elif len(points) != sum(sections.values()) or any(
                sub != 0 or eid not in sections or sec > sections[eid] for sub, eid, sec in points):
            raise ValueError(f"Неверный набор сечений. Ожидалось {sum(sections.values())}, получено {len(points)}")
        counts[key] = len(points)
        counts[key + "_expected"] = len(points) * len(fields) * len(combos)
        counts[key + "_compared"] = 0
        maxima = report["max_abs"][key] = dict.fromkeys(fields, 0.0) if combos else {}
        for point in sorted(points):
            rows, results = base.get(point, {}), actual.get(point, {})
            missing_cases = sorted(set(cases) - rows.keys())
            missing_rsn = sorted(combos.keys() - results.keys())
            if missing_cases or missing_rsn:
                report["errors"].append(dict(point=point, missing_cases=missing_cases, missing_rsn=missing_rsn))
            if key == "sections" and has_rsu and point not in rsu:
                report["errors"].append(dict(missing_rsu=point))
            if missing_cases:
                continue
            if key == "sections" and has_rsu:
                verify_rsu(point, rsu.get(point, []), rows, plan, report, fields)
            for idx, result in results.items():
                weights = combos[idx]
                for j, field in enumerate(fields):
                    terms = [(w, rows[case][j]) for w, case in zip(weights, cases) if w]
                    expected = number(math.fsum(w * v for w, v in terms))
                    value = result[j]
                    delta = number(abs(expected - value))
                    limit = (math.fsum(abs(w) * step(v, places, raw_id) for w, v in terms)
                             + step(value, 6 if fields is U else 5, combined_id) + 1e-12)
                    counts["comparisons"] += 1
                    counts[key + "_compared"] += 1
                    maxima[field] = max(maxima[field], float(f"{delta:.10g}"))
                    if fields is U and delta > limit and model.get("units",{}).get("displacements")==2:
                        # В 2024.2.3.0 при мм таблицы 5 и 23 используют разные пороги показа.
                        # Отсутствующие строки всё равно считаются ошибкой.
                        zlim = (math.fsum(abs(w)*(step(v,places,5) if v else 1e-4) for w,v in terms)
                                + (step(value,6,23) if value else 2e-4) + 1e-12)
                        if delta <= zlim:
                            counts["zero_limited"] += 1
                            sample = report.setdefault("zero_limited_examples", [])
                            if len(sample)<10:
                                sample.append(dict(rsn=idx, point=point, component=field, expected=expected,
                                                   actual=value, delta=delta, tolerance=zlim))
                            continue
                    if delta > limit:
                        counts["mismatches"] += 1
                        report["errors"].append(dict(rsn=idx, point=point, component=field,
                                                     expected=expected, actual=value, delta=delta,
                                                     tolerance=limit))


def main():
    report = dict(status="failed", counts={}, max_abs={}, errors=[])
    try:
        if len(sys.argv) != 3:
            raise ValueError("python check_rsn.py plan.json <каталог CSV>")
        verify(read(sys.argv[1]), Path(sys.argv[2]), report)
        if not report["errors"]:
            report["status"] = "ok"
    except (OSError, ValueError, TypeError, KeyError, IndexError, AttributeError, ArithmeticError, csv.Error) as err:
        report["errors"].append(str(err))
    print(json.dumps(report, allow_nan=False))
    return int(report["status"] != "ok")


if __name__ == "__main__":
    sys.exit(main())
