"""Баланс учебной рамы КЭ 10 по результатам ЛИРА-САПР 2024.

python -B reactions.py <папка с model.json, readback.json и CSV>
Только локальная проверка обмена. РСУ не являются единым состоянием рамы.
"""
from collections import defaultdict
import csv
import json
import math
from pathlib import Path
import re
import sys


class Review(ValueError):
    """Модель за пределами проверяемой постановки."""


def need(test, message, error=ValueError):
    if not test:
        raise error(message)


def number(value):
    need(not isinstance(value, bool) and math.isfinite(float(value)), f"Не число {value!r}")
    return float(value)


def integer(value, lower=1):
    need(re.fullmatch(r"[0-9]+", str(value).strip()) and int(value) >= lower,
         f"Недопустимый номер {value!r}")
    return int(value)


def read(path):
    def unique(pairs):
        data = {}
        for k, v in pairs:
            need(k not in data, f"Дубликат ключа {k} в {path.name}")
            data[k] = v
        return data
    return json.loads(path.read_text(encoding="utf-8-sig"), object_pairs_hook=unique)


def text_file(path):
    try:
        return path.read_text(encoding="utf-8-sig")
    except UnicodeDecodeError:
        return path.read_text(encoding="cp1251")


# Три координаты силы и три момента, в одном порядке XYZ.
XYZ = ((1., 0., 0.), (0., 1., 0.), (0., 0., 1.))
ZERO = (0.,) * 6
KEYS = ("FX", "FY", "FZ", "MX", "MY", "MZ")
TF = 9.80665


def scale(k, v):
    return tuple(k * a for a in v)


def add(*vectors):
    return tuple(map(math.fsum, zip(*vectors))) if vectors else ZERO


def subtract(a, b):
    return tuple(x - y for x, y in zip(a, b))


def cross(a, b):
    x, y, z = a
    u, v, w = b
    return y*w-z*v, z*u-x*w, x*v-y*u


def transfer(r, wrench):
    """Перенос силы и пары от точки с радиус-вектором r к началу координат."""
    return wrench[:3] + add(wrench[3:], cross(r, wrench[:3]))


def axes(p, q, angle=0.):
    vector = subtract(q, p)
    length = math.hypot(*vector)
    need(length > 0, "Стержень нулевой длины")
    x = scale(1 / length, vector)
    horizontal = math.hypot(*x[:2])
    need(not horizontal or horizontal > 1e-6, "Почти вертикальный стержень. Проверьте местные оси.", Review)
    y = scale(1/horizontal, cross(XYZ[2], x)) if horizontal else (0., -1., 0.)
    z = cross(x, y)
    # Правый поворот вокруг x₁. Угол таблицы 17 в градусах.
    radians = math.radians(angle)
    c, s = math.cos(radians), math.sin(radians)
    return length, (x, add(scale(c, y), scale(s, z)), add(scale(-s, y), scale(c, z)))


def rotate(basis, v):
    return add(*(scale(k, axis) for k, axis in zip(v, basis)))


def end_action(basis, forces, side):
    # Усилия, с которыми узел действует на стержень. side=+1 в начале, -1 в конце.
    n, mx, my, qz, mz, qy = forces
    return scale(side, rotate(basis, (-n, qy, qz)) + rotate(basis, (mx, my, mz)))


def indexed(rows):
    data = {}
    for idx, *row in rows:
        key = integer(idx)
        need(key not in data, f"Дубликат номера {idx}")
        data[key] = row
    return data


def geometry(model):
    label = model["systemLabel"]
    need(label in (2, 5), "Поддерживаются только признаки 2 и 5", Review)
    units = model.get("units") or {}
    need(units.get("geometry") == 0 and units.get("force") == 4 and units.get("forceLength") == 0,
         "Проверьте единицы. Требуются геометрия в м, усилия в кН и кН·м", Review)
    for k in ("barAxes", "nodeAxes", "angles", "offsets", "rotations", "localAxes"):
        need(not model.get(k), f"Требуется ручная проверка {k}", Review)
    nodes = {i: tuple(map(number, p)) for i, p in indexed(model["nodes"]).items()}
    need(nodes and all(len(p) == 3 for p in nodes.values()), "Нет координат XYZ")
    if label == 2:
        need(len({p[1] for p in nodes.values()}) == 1, "Схема 2 вне плоскости XZ", Review)
    angles = indexed(model.get("table17") or [])
    bars = {}
    for i, (kind, link) in indexed(model["elements"]).items():
        need(integer(kind) == 10, f"Элемент {i} не КЭ 10", Review)
        a, b = map(integer, link.split(",") if isinstance(link, str) else link)
        need(a in nodes and b in nodes, f"У стержня {i} отсутствует узел")
        bars[i] = (a, b, *axes(nodes[a], nodes[b], number(angles.get(i, [0])[0])))
    need(bars, "Пустая схема")
    supports = {}
    for i, flags in indexed(model["restraints"]).items():
        need(i in nodes and len(flags) in (6, 7), f"Проверьте связи узла {i}")
        need(all(v in ("", "0", "1", 0, 1, None) for v in flags), f"Нестандартные связи {i}", Review)
        fixed = [v in (1, "1") for v in flags]
        need(not any(fixed[6:]), f"Депланация в узле {i}", Review)
        if any(fixed):
            supports[i] = fixed[:6]
    need(supports, "Не найдены опорные связи")
    return nodes, bars, supports


def validate_input(folder, model, report, readback, nodes, bars, supports):
    path = folder / "input.txt"
    if not path.exists():
        report["warnings"].append("Нет input.txt для сверки исходной схемы и нагрузок на опоры.")
        return
    text = text_file(path)
    from loadplan import document_blocks
    docs = document_blocks(text)
    need({0, 1, 4, 5} <= docs.keys(), "Неполный текст схемы")
    need(not docs.keys() - {0, 1, 2, 3, 4, 5, 6, 7, 8, 17, -13},
         "Дополнительные документы схемы требуют ручной проверки осей, вставок и связей", Review)
    header = {int(k): v.strip() for k, v in re.findall(r"(?:^|(?<=/))\s*(\d+)\s*;([^/]*)/", docs[0])}
    report["model"] = header.get(1)
    need(integer(header[2]) == model["systemLabel"], "Не совпадает признак схемы")
    need(header[33].split() == "M 1 CM 100 T 1 C 1".split(), "Неизвестные единицы input.txt", Review)

    def rows(k):
        return [s.split() for s in docs.get(k, "").split("/") if s.strip()]

    angles = {}
    for row in rows(17):
        need(len(row) == 2, "Нестандартное задание местных осей в документе 17", Review)
        i, value = integer(row[0]), number(row[1])
        need(i in bars and i not in angles, f"Неверный номер стержня в документе 17, КЭ {i}")
        angles[i] = value
    expected_angles = indexed(model.get("table17") or [])
    for i in bars:
        need(math.isclose(angles.get(i, 0), number(expected_angles.get(i, [0])[0]), abs_tol=1e-5, rel_tol=5e-6),
             f"Угол КЭ {i} не совпадает с input.txt")
    joints = []
    for row in rows(2):
        need(len(row) == 4 and number(row[3]) == 0, "Поддерживаются только абсолютные шарниры", Review)
        joints.append(tuple(map(integer, row[:3])))
    need(sorted(joints) == sorted(hinges(model)), "Шарниры в model.json и input.txt различаются")
    members = rows(1)
    need(all(len(row) == 4 and row[0] == "10" for row in members),
         "В стержнях обнаружены дополнительные поля, углы или иной тип КЭ", Review)
    need(bars.keys() == set(range(1, len(members)+1)), "Разная нумерация стержней")
    for i, row in enumerate(members, 1):
        need(tuple(map(integer, row[2:])) == bars[i][:2], f"Расхождение узлов стержня {i}")
    coords = rows(4)
    need(nodes.keys() == set(range(1, len(coords)+1)), "Разная нумерация узлов")
    for i, row in enumerate(coords, 1):
        need(len(row) == 3 and math.dist(nodes[i], tuple(map(number, row))) < 1e-5,
             f"Расхождение координат узла {i}")
    constrained = {}
    for i, *flags in rows(5):
        n = integer(i)
        need(n not in constrained, f"Несколько строк связей для узла {n}", Review)
        constrained[n] = set(map(integer, flags))
    expected = {i: {d for d, yes in enumerate(flags, 1) if yes} for i, flags in supports.items()}
    need(constrained == expected, "Закрепления в model.json и input.txt различаются")

    # Нагрузка в закреплённой степени свободы может взаимно сократиться с
    # соответствующей реакцией. Проверяем её отдельно по исходному тексту решателя.
    values = {integer(i): tuple(map(number, v)) for i, *v in rows(7)}
    need(len(values) == len(rows(7)), "Дубли кодов величины нагрузки")
    actual = sorted((int(t), int(code), int(direction), int(case), values[integer(index)])
                    for t, code, direction, index, case in rows(6))
    recorded = sorted((int(d["target"]), int(d["code"]), int(d["direction"]),
                       int(d["case"]), tuple(map(number, d["values"]))) for d in readback["loads"])
    need(actual == recorded, "Нагрузки в readback.json и input.txt различаются")
    report["input_checked"] = True


def table(folder, table_id, groups, bars):
    files = list(folder.glob(f"*.{table_id}_1.full.csv"))
    need(len(files) == 1, f"Требуется одна таблица *.{table_id}_1.full.csv, найдено {len(files)}")
    name = files[0].name
    rows = csv.reader(text_file(files[0]).splitlines(), delimiter=";", strict=True)
    header = [s.strip().upper() for s in next(rows, [])]
    result = {i: defaultdict(dict) for i in groups}
    fields = ("N", "MX", "MY", "QZ", "MZ", "QY")
    for parts in rows:
        if not parts or not any(p.strip() for p in parts):
            continue
        row = dict(zip(header, (p.strip() for p in parts)))
        if re.fullmatch(r"\d+-S", row["CODE"]):
            continue
        at = f"{name}, строка {rows.line_num}"
        need(integer(row["СУПЭЛЕМ"], 0) == 0, f"{at}. Суперэлементы не поддерживаются", Review)
        need(row["КОЭ/ТИП КЭ"].rsplit("/", 1)[-1].strip() == "10", f"{at}. Требуется КЭ 10", Review)
        need(not any(number(row[k]) for k in ("RY", "RZ", "BW", "TW")),
             f"{at}. Отпор грунта или депланация", Review)
        group = integer(row["ЗАГР"] if table_id == 6 else parts[2].split()[0])
        eid, section = integer(row["ЭЛЕМ"]), integer(row["СЕЧ"])
        need(group in result and eid in bars, f"{at}. Другой набор загружений или элементов")
        cell = result[group][eid]
        need(section not in cell, f"{at}. Повтор сечения {section} у КЭ {eid}")
        cell[section] = tuple(number(row[k]) for k in fields)
    counts = {}
    for group, members in result.items():
        need(members.keys() == bars.keys(), f"{name}. В группе {group} отсутствуют элементы {sorted(bars.keys()-members.keys())}")
        for eid, data in members.items():
            n = counts.setdefault(eid, len(data))
            need(n >= 2 and len(data) == n and min(data) == 1 and max(data) == n,
                 f"{name}. Группа {group}, КЭ {eid}. Пропуск сечения или менее двух сечений.")
    return result, counts


def loads_by_case(readback, cases, nodes, bars, report):
    need(readback["units"] == "tf" and readback["length"] == "m",
         "Для readback.json требуются тс и м", Review)
    # Отдельные воздействия хранятся относительно узла или начала стержня.
    data = {n: [] for n in cases}
    for item in readback["loads"]:
        target = integer(item["target"])
        code = integer(item["code"], 0)
        case, direction = integer(item["case"]), integer(item["direction"])
        need(case in data and direction <= 6, f"Проверьте нагрузку {item}")
        need(code in (0, 5, 6, 7, 15, 16, 17), f"Неподдерживаемый тип нагрузки {code}", Review)
        values = tuple(map(number, item["values"]))
        basis = XYZ
        if code == 0:
            need(target in nodes and len(values) == 2 and values[1] == 0,
                 f"Нестандартная узловая нагрузка {item}", Review)
            parts = [(values[0], 0.)]
            ref = nodes[target]
        else:
            need(target in bars, f"Нет стержня {target}")
            a, b, length, local = bars[target]
            ref = nodes[a]
            if code < 10:
                basis = local
                report["local_loads"] += 1
                dx, dy, dz = local[0]
                proven = (not dz and direction in (2, 3)) or (dx and not dy and direction == 3)
                if code != 5 or not proven:
                    report["warnings"].append(f"КЭ {target}. Этот тип местной нагрузки не проверен на выгрузке ЛИРЫ.")
            if direction > 3:
                report["warnings"].append(f"КЭ {target}. Для момента на стержне сверьте знаки и единицы вручную.")
            q, x, r, y = values
            if code % 10 == 5:
                need(0 <= x <= length and r == y == 0, f"Привязка силы вне стержня {target}")
                need(0 < x < length, "Сила на самом конце стержня требует сверки с узловыми нагрузками", Review)
                parts = [(q, x)]
            elif code % 10 == 6:
                need(x == r == y == 0, f"Проверьте распределённую нагрузку КЭ {target}", Review)
                parts = [(q * length, length / 2)]
            else:
                need(0 <= x < y <= length and direction <= 3,
                     f"Проверьте участок трапеции КЭ {target}")
                # Две треугольные составляющие. Верно и при нулевой суммарной силе.
                span = y - x
                parts = [(q * span / 2, x + span / 3), (r * span / 2, y - span / 3)]
        for magnitude, distance in parts:
            vec = scale(-TF * magnitude, basis[(direction - 1) % 3])
            wrench = vec + ZERO[:3] if direction <= 3 else ZERO[:3] + vec
            if distance:
                wrench = transfer(scale(distance, local[0]), wrench)
            data[case].append((code == 0, target, ref, wrench))
    return data


def hinges(model):
    # Строка 15 содержит 7 степеней свободы на каждом конце. 0 и "" неравнозначны.
    result = []
    for eid, fields in indexed(model.get("table15") or []).items():
        for i, value in enumerate(fields):
            if value is None or value == "":
                continue
            end, dof = i // 7 + 1, i % 7 + 1
            need(dof in (4, 5, 6) and number(value) == 0,
                 f"КЭ {eid}. Допускаются только нулевые вращательные шарниры", Review)
            result.append((eid, end, dof))
    return result


def check_tables(model, bars):
    for key, width, default in (("table14", 7, 0), ("table15", 14, 0), ("table17", 1, 0),
                                ("table22", 1, None), ("table28", 1, 1)):
        if not model.get(key):
            continue
        data = indexed(model[key])
        need(data.keys() == bars.keys(), f"Неполная {key}")
        for eid, row in data.items():
            need(len(row) == width, f"Неизвестный формат {key}", Review)
            if key == "table14":
                row = row[:6]
            if key == "table22":
                need(integer(row[0]) >= 2, f"Менее двух сечений КЭ {eid}")
            elif key in ("table15", "table17"):
                continue
            else:
                need(all(number(v) == default for v in row),
                     f"{key} КЭ {eid}. Допускаются только элементы без вставок и множителей", Review)


def case_info(model, readback, plan):
    names = {integer(i): name for i, name in readback["names"].items()}
    if model.get("cases"):
        table_names = {i: row[0] for i, row in indexed(model["cases"]).items()}
        need(names.keys() == table_names.keys(), "Набор загружений model.json отличается")
        names = table_names
    names = dict(sorted(names.items()))
    if plan:
        need([integer(c["id"]) for c in plan["cases"]] == list(names), "Набор загружений plan.json отличается")
    need(names and list(names) == list(range(1, len(names)+1)), "Нужны загружения с номерами от 1 подряд")
    combos = {}
    for entry in (plan, readback, model):
        if not entry.get("rsn"):
            continue
        current = {}
        for i, row in enumerate(entry["rsn"], 1):
            factors = tuple(map(number, row["factors"]))
            need(len(factors) == len(names) and any(factors), f"Неверные коэффициенты РСН {i}")
            current[i] = (row["name"], factors)
        if combos:
            need(current.keys() == combos.keys() and all(
                math.isclose(a, b, rel_tol=1e-7, abs_tol=1e-10)
                for i in combos for a, b in zip(combos[i][1], current[i][1])),
                "В разных источниках не совпадают коэффициенты РСН")
        else:
            combos = current
    return names, combos


def compact(w):
    return {k: float(f"{v:.10g}") for k, v in zip(KEYS, w)}


def balance(title, measurements, warnings, relative, nscale=1.):
    # Полное усечение младшего разряда экспорта и округление при переводе тс.
    residual = add(*measurements)
    tol = tuple(ABS[i] * nscale + relative * math.fsum(abs(m[i]) for m in measurements)
                for i in range(6))
    need(all(math.isfinite(x) for x in residual + tol), "Переполнение при расчёте баланса")
    bad = [k for k, v, t in zip(KEYS, residual, tol) if abs(v) > t]
    if bad:
        warnings.append(dict(where=title, components=bad, residual=compact(residual), tolerance=compact(tol)))
    return residual, tol


ABS = (0.000035,)*3 + (0.00012,)*3
REL = {"cases": 2.5e-6, "rsn": 1.2e-5}


def analyze(nodes, bars, supports, members, inputs, relative, releases):
    nodal = defaultdict(list)
    bar_loads = defaultdict(list)
    external = []
    issues = []
    for on_node, target, ref, applied in inputs:
        if on_node:
            nodal[target].append(scale(-1, applied))
        else:
            bar_loads[target].append(applied)
        external.append(transfer(ref, applied))

    node_max, bar_max = [0.]*6, [0.]*6
    for i, (a, b, _, basis) in bars.items():
        cuts = members[i]
        start = end_action(basis, cuts[1], 1)
        end = end_action(basis, cuts[len(cuts)], -1)
        nodal[a].append(start)
        nodal[b].append(end)
        values = [start, transfer(subtract(nodes[b], nodes[a]), end)] + bar_loads[i]
        residual, _ = balance(f"КЭ {i}", values, issues, relative)
        bar_max = list(map(max, bar_max, map(abs, residual)))

    # Нулевой момент проверяется отдельно в местной системе самого сечения.
    release_values = []
    for eid, end, dof in releases:
        cuts = members[eid]
        section = 1 if end == 1 else len(cuts)
        component, pos = {4: ("MX", 1), 5: ("MY", 2), 6: ("MZ", 4)}[dof]
        value = cuts[section][pos]
        tol_hinge = 1e-5
        row = dict(element=eid, end=end, section=section, component=component,
                   moment=value, tolerance=tol_hinge, ok=abs(value) <= tol_hinge)
        release_values.append(row)
        if not row["ok"]:
            issues.append(dict(where="Шарнир", **row))

    reactions, reaction_resultants = [], []
    for i, xyz in nodes.items():
        fixed = supports.get(i, [False] * 6)
        action = add(*nodal[i])
        reaction = tuple(v if lock else 0. for v, lock in zip(action, fixed))
        if i in supports:
            reactions.append(dict(node=i, **compact(reaction)))
            reaction_resultants.append(transfer(xyz, reaction))
        free_parts = [tuple(0. if lock else v for lock, v in zip(fixed, w)) for w in nodal[i]]
        residual, _ = balance(f"Свободные компоненты узла {i}", free_parts, issues, relative)
        node_max = list(map(max, node_max, map(abs, residual)))

    residual, tol = balance("Рама", external + reaction_resultants, issues, relative, max(1, len(supports)))
    return dict(status="failed" if issues else "ok", reactions=reactions, hinges=release_values, external=compact(add(*external)),
                support_sum=compact(add(*reaction_resultants)), residual=compact(residual), tolerance=compact(tol),
                free_max_abs=compact(node_max), member_max_abs=compact(bar_max), errors=issues)


def verify(folder, report):
    model = read(folder / "model.json")
    readback = read(folder / "readback.json")
    plan = read(folder / "plan.json") if (folder / "plan.json").exists() else {}
    nodes, bars, supports = geometry(model)
    validate_input(folder, model, report, readback, nodes, bars, supports)
    check_tables(model, bars)
    releases = hinges(model)
    if any(dof != 5 for _, _, dof in releases):
        report["warnings"].append("На выгрузке ЛИРЫ проверены только шарниры MY.")
    angles = indexed(model.get("table17") or [])
    for i, (_, _, _, basis) in bars.items():
        dx, dy, dz = basis[0]
        if (dx and dy) or (dy and dz) or (dx and dz and number(angles.get(i, [0])[0])):
            report["warnings"].append(f"КЭ {i}. На выгрузках подтверждены ортогональные рамы и наклоны XZ без поворота.")
    cases, combos = case_info(model, readback, plan)
    if not model.get("table22"):
        report["limits"] += " Без таблицы 22 последнее сечение определяется по максимальному номеру в CSV."
    data = loads_by_case(readback, cases, nodes, bars, report)
    raw, counts = table(folder, 6, cases, bars)
    if model.get("table22"):
        need(counts == {integer(e): integer(n) for e, n in model["table22"]},
             "Число сечений в CSV и таблице 22 не совпадает")
    if combos:
        combined, other_counts = table(folder, 58, combos, bars)
        need(counts == other_counts, "Число сечений по загружениям и РСН различается")
    else:
        need(not any(folder.glob("*.58_1.full.csv")), "Есть CSV РСН без коэффициентов")
    report.update(systemLabel=model["systemLabel"], counts=dict(
        nodes=len(nodes), elements=len(bars), sections=sum(counts.values()), supports=len(supports),
        cases=len(cases), rsn=len(combos), loads=len(readback["loads"]), hinges=len(releases),
        rotated=sum(number(row[1]) != 0 for row in model.get("table17") or []),
        inclined=sum(0 < abs(basis[0][2]) < 1 for a, b, length, basis in bars.values())))
    for i, name in cases.items():
        report["cases"].append(dict(id=i, name=name, **analyze(
            nodes, bars, supports, raw[i], data[i], REL["cases"], releases)))
    for i, (name, factors) in combos.items():
        inputs = [(on_node, target, ref, scale(weight, v)) for j, weight in zip(cases, factors) if weight
                  for on_node, target, ref, v in data[j]]
        report["rsn"].append(dict(id=i, name=name, factors=factors, **analyze(
            nodes, bars, supports, combined[i], inputs, REL["rsn"], releases)))
    entries = report["cases"] + report["rsn"]
    released = [h for row in entries for h in row["hinges"]]
    report["counts"]["hinge_checks"] = len(released)
    report["counts"]["hinge_mismatches"] = sum(not h["ok"] for h in released)
    report["max_abs_hinge_moment"] = max((abs(h["moment"]) for h in released), default=None)
    report["max_abs"] = {k: max(abs(item["residual"][k]) for item in entries) for k in KEYS}
    report["counts"]["failed_groups"] = sum(row["status"] != "ok" for row in entries)
    if not report["counts"]["failed_groups"]:
        report["status"] = "review" if report["warnings"] else "ok"


def check(folder):
    report = dict(status="failed", model=None, input_checked=False, cases=[], rsn=[], local_loads=0, warnings=[], errors=[],
                  units=dict(force="kN", moment="kN*m", length="m", kN_per_tf=TF),
                  convention="Глобальные XYZ, реакции опор на раму. Пары по правой руке. "
                  "Суммы моментов относительно (0,0,0). Положительная входная нагрузка направлена против заданной глобальной или местной оси.",
                  limits="Тест обмена для линейной рамы КЭ 10 с одноосным поворотом сечений, без "
                  "жёстких вставок и полужёстких узлов. Проверяются загружения и РСН, не РСУ.",
                  tolerance_rule=dict(absolute=compact(ABS), relative=REL,
                                      rule="Абсолютная часть плюс коэффициент на сумму модулей слагаемых. "
                                      "Для рамы абсолютная часть умножается на число опор."))
    try:
        verify(folder, report)
    except Review as err:
        report["status"] = "review"
        report["warnings"].append(str(err))
    except (OSError, ValueError, TypeError, KeyError, IndexError, AttributeError, ArithmeticError, csv.Error) as err:
        report["errors"].append(str(err))
    return report


if __name__ == "__main__":
    result = (check(Path(sys.argv[1])) if len(sys.argv) == 2 else
              dict(status="failed", errors=["python reactions.py <каталог CSV>"]))
    print(json.dumps(result, ensure_ascii=True, allow_nan=False))
    sys.exit({"ok": 0, "failed": 1, "review": 2}[result["status"]])
