"""Ортогональные рамы для ЛИРА-САПР 2024. Python 3.10+, стандартная библиотека."""
from __future__ import annotations

import bisect
import json
import math
import re
import sys
from collections import defaultdict
from itertools import product
from pathlib import Path

MAX_NODES, MAX_ELEMENTS, MAX_BYTES = 30_000, 60_000, 32 * 1024**2
EPS = 1e-7
DOFS = ("X", "Y", "Z", "UX", "UY", "UZ", "W")
ACTIVE = {2: ("X", "Z", "UY"), 5: DOFS[:6]}
PARTS = ("columns", "beamsX", "beamsY")
LIMIT_NOTE = "Проверка топологии не доказывает устойчивость, прочность или корректность расчётной модели."


def require(ok, message):
    if not ok:
        raise ValueError(message)


def strict_object(pairs):
    out = {}
    for key, value in pairs:
        require(key not in out, f"Дубликат ключа JSON {key!r}.")
        out[key] = value
    return out


def number(x):
    return type(x) in (float, int) and math.isfinite(x)


def int_id(x):
    return type(x) is int and 1 <= x <= 2_147_483_647


def read_json(path):
    def invalid(s):
        raise ValueError(f"Недопустимое число {s}.")
    require(path.stat().st_size <= MAX_BYTES, "Входной JSON превышает 32 МиБ.")
    obj = json.loads(path.read_text(encoding="utf-8-sig"), object_pairs_hook=strict_object,
                     parse_constant=invalid)
    require(isinstance(obj, dict), "Ожидается объект JSON.")
    return obj


def check_keys(obj, required, optional=()):
    require(isinstance(obj, dict), "Ожидается объект JSON.")
    missing = set(required) - obj.keys()
    extra = obj.keys() - set(required) - set(optional)
    require(not missing, f"Недостающие поля {sorted(missing)}.")
    require(not extra, f"Неизвестные поля {sorted(extra)}.")


def vector(x, n, bound, key):
    seq = x if isinstance(x, list) else [x] * n
    require(len(seq) == n and all(int_id(v) and v <= bound for v in seq),
            f"{key} — целое 1…{bound} или {n} таких чисел.")
    return seq


def coordinates(start, lengths, name):
    require(isinstance(lengths, list) and 1 <= len(lengths) <= 500,
            f"{name} должен содержать от 1 до 500 шагов.")
    out = [start]
    for v in lengths:
        require(number(v) and 1e-5 <= v <= 1e6, f"Недопустимый шаг в {name}.")
        out.append(round(out[-1] + v, 9))
    return out


def section_valid(row):
    # Не вычисляем и не заменяем коэффициенты. Полную проверку строки выполняет сама ЛИРА.
    return (isinstance(row, list) and len(row) == 9 and int_id(row[0])
            and all(c is None or number(c) or (isinstance(c, str) and
                    not any(ch in c for ch in "\t\r\n\0")) for c in row)
            and isinstance(row[4], str) and bool(row[4].strip()))


def support_flags(s, label):
    if s == "fixed":
        s = list(ACTIVE[label])
    elif s == "pinned":
        s = [d for d in ACTIVE[label] if d in ("X", "Y", "Z")]
    require(isinstance(s, list) and all(d in ACTIVE[label] for d in s) and
            len(s) == len(set(s)), f"Некорректные связи {s!r} для признака {label}.")
    return [1 if d in s else None for d in DOFS]


def base_supports(raw, nx, ny, label):
    if not isinstance(raw, dict):
        raw = {"default": raw}
    check_keys(raw, ["default"], ["overrides"])
    flags = support_flags(raw["default"], label)
    overrides = raw.get("overrides", [])
    require(isinstance(overrides, list), "overrides должен быть массивом.")
    points = {}
    for entry in overrides:
        check_keys(entry, ["i", "j", "dofs"])
        i, j = entry["i"], entry["j"]
        require(int_id(i) and int_id(j) and i <= nx and j <= ny and (i, j) not in points,
                "Неверная или повторная позиция опоры.")
        points[i, j] = support_flags(entry["dofs"], label)
    return {(i, j): points.get((i, j), flags)
            for j in range(1, ny+1) for i in range(1, nx+1)}


def build(grid):
    """Формирует только таблицы ввода и привязанные к ним номера. Координаты в метрах."""
    label = grid.get("systemLabel")
    require(type(label) is int and label in ACTIVE, "Поддерживаются только признаки 2 и 5.")
    is3 = label == 5
    check_keys(grid, ["systemLabel", "spansX", "heights", "sections", "stiffnesses", "supports"]
               + (["spansY"] if is3 else []), ["description", "origin", "divisions", "loadValues", "selfWeight"])
    start = grid.get("origin", [0, 0, 0])
    require(isinstance(start, list) and len(start) == 3 and
            all(number(v) and abs(v) <= 1e7 for v in start), "Проверьте начало координат origin.")
    require(is3 or start[1] == 0, "Для плоской рамы Y должен быть нулевым.")
    xs = coordinates(start[0], grid["spansX"], "spansX")
    ys = coordinates(start[1], grid["spansY"], "spansY") if is3 else [0]
    zs = coordinates(start[2], grid["heights"], "heights")
    nx, ny, nf = len(xs), len(ys), len(zs)-1
    sections = grid["stiffnesses"]
    require(isinstance(sections, list) and 1 <= len(sections) <= 1000 and
            all(section_valid(r) and r[0] == k for k, r in enumerate(sections, 1)),
            "stiffnesses требует от 1 до 1000 полных строк таблицы 9 с номерами от 1 по порядку.")
    kinds = PARTS if is3 else PARTS[:2]
    check_keys(grid["sections"], kinds)
    split = grid.get("divisions", {})
    check_keys(split, [], kinds)
    props, parts = {}, {}
    total = intermediate = 0
    for kind, coord, copies in zip(kinds, (zs, xs, ys), (nx*ny, nf*ny, nf*nx)):
        props[kind] = vector(grid["sections"][kind], nf, len(sections), f"sections.{kind}")
        n = parts[kind] = vector(split.get(kind, 1), len(coord)-1, 200, f"divisions.{kind}")
        require(all((b-a) / p >= 1e-5 for a, b, p in zip(coord, coord[1:], n)),
                f"Слишком мелкая разбивка {kind}. Минимальная длина КЭ 0,00001 м.")
        total += sum(n)*copies
        intermediate += (sum(n)-len(n))*copies
    node_total = nx*ny*(nf+1) + intermediate
    require(total <= MAX_ELEMENTS and node_total <= MAX_NODES,
            f"Запрос даёт {node_total} узлов и {total} КЭ. Пределы {MAX_NODES} и {MAX_ELEMENTS}.")
    supports = base_supports(grid["supports"], nx, ny, label)
    desc = grid.get("description", "Стержневая рама")
    require(isinstance(desc, str) and len(desc.encode("utf-16-le")) <= 510 and "\0" not in desc,
            "В description допустимо до 255 символов UTF-16.")
    mode = grid.get("loadValues", 0)
    require(type(mode) is int and mode in (0, 1), "loadValues должен быть 0 или 1.")
    nodes, bars, assignments, restraints = [], [], [], []
    model = dict(systemLabel=label, description=desc, loadValues=mode, nodes=nodes,
                 elements=bars, restraints=restraints, stiffnesses=sections, assignments=assignments)
    if "selfWeight" in grid:
        w = grid["selfWeight"]
        require(number(w) and 1e-37 <= w <= 3e38, "selfWeight должен быть положительным числом.")
        model["selfWeight"] = w

    def axis(k, x):
        return dict(index=k, coordinate=x, nodes=[], columns=[], beamsX=[], beamsY=[])

    ax = [axis(i, x) for i, x in enumerate(xs, 1)]
    ay = [axis(j, y) for j, y in enumerate(ys, 1)]
    levels = [dict(level=k, z=z, nodes=[], joints=[], columns=[], beamsX=[], beamsY=[])
              for k, z in enumerate(zs)]
    groups = dict(systemLabel=label, axesX=ax, axesY=ay, levels=levels,
                  columns=[], beamsX=[], beamsY=[], members=[], supports=[])
    joints = {}

    def add_node(xyz, i, j, k):
        node = len(nodes)+1
        nodes.append([node, *xyz])
        if i is not None:
            ax[i-1]["nodes"].append(node)
        if j is not None:
            ay[j-1]["nodes"].append(node)
        if k is not None:
            levels[k]["nodes"].append(node)
        return node

    for k, z in enumerate(zs):
        for j, y in enumerate(ys, 1):
            for i, x in enumerate(xs, 1):
                node = joints[i, j, k] = add_node([x, y, z], i, j, k)
                levels[k]["joints"].append(dict(i=i, j=j, node=node))
                if not k and any(supports[i, j]):
                    restraints.append([node, *supports[i, j]])
                    groups["supports"].append(node)
    require(restraints, "Не задано ни одной опоры.")

    def member(i, j, k, kind):
        vertical = kind == "columns"
        along_x = kind == "beamsX"
        along_y = kind == "beamsY"
        n = parts[kind][(k if vertical else i if along_x else j) - 1]
        a = joints[i, j, k-vertical]
        b = joints[i+along_x, j+along_y, k]
        origin, end = nodes[a-1][1:], nodes[b-1][1:]
        path = [a]
        for s in range(1, n):
            xyz = [round(u + (v-u)*s/n, 9) for u, v in zip(origin, end)]
            path.append(add_node(xyz, None if along_x else i,
                                 None if along_y else j, None if vertical else k))
        path.append(b)
        ids = []
        section = props[kind][k-1]
        for left, right in zip(path, path[1:]):
            eid = len(bars)+1
            bars.append([eid, 10, f"{left}, {right}"])
            assignments.append([eid, section])
            ids.append(eid)
        groups[kind].extend(ids)
        levels[k][kind].extend(ids)
        if not along_x:
            ax[i-1][kind].extend(ids)
        if not along_y:
            ay[j-1][kind].extend(ids)
        groups["members"].append(dict(kind=kind, i=i, j=j, level=k,
                                      section=section, nodes=path, elements=ids))

    for k in range(1, nf+1):
        for kind in kinds:
            for j in range(1, ny+1-(kind == "beamsY")):
                for i in range(1, nx+1-(kind == "beamsX")):
                    member(i, j, k, kind)
    require(len(nodes) == node_total and len(bars) == total, "Ошибка нумерации сетки.")
    return model, groups



def crossings(horizontal, vertical):
    """Пересечения в плоскости. Дерево хранит наибольший правый конец в диапазоне Y."""
    if not horizontal or not vertical:
        return
    ys = sorted((y, idx) for _, _, y, idx in horizontal)
    pos = {idx: i for i, (_, idx) in enumerate(ys)}
    n = len(ys)
    no = (-math.inf, 0)
    tree = [no] * (2*n)
    horizontal.sort()
    cursor = 0
    for low, high, x, eid in sorted(vertical, key=lambda a: a[2]):
        while cursor < n and horizontal[cursor][0] < x-EPS:
            _, right, _, idx = horizontal[cursor]
            cursor += 1
            j = n+pos[idx]
            tree[j] = (right, idx)
            while j > 1:
                j //= 2
                tree[j] = max(tree[2*j], tree[2*j+1])
        i = n + bisect.bisect_right(ys, (low+EPS, math.inf))
        j = n + bisect.bisect_left(ys, (high-EPS, 0))
        best = no
        while i < j:
            if i % 2:
                best = max(best, tree[i])
                i += 1
            if j % 2:
                j -= 1
                best = max(best, tree[j])
            i //= 2
            j //= 2
        if best[0] > x+EPS:
            yield best[1], eid


def orthogonal_checks(nodes, segments, error):
    """Точное совпадение линий после округления до 1e-7 м, концы исключены."""
    xyz = {i: tuple(round(x, 7) for x in pt) for i, pt in nodes.items()}
    for axis, bars in enumerate(segments):
        by_line, points = defaultdict(list), defaultdict(list)
        s, t = [d for d in range(3) if d != axis]
        for eid, a, b in bars:
            p, q = xyz[a], xyz[b]
            lo, hi = sorted((p[axis], q[axis]))
            by_line[p[s], p[t]].append((lo, hi, eid))
        for node, p in xyz.items():
            if (p[s], p[t]) in by_line:
                points[p[s], p[t]].append((p[axis], node))
        for key, intervals in by_line.items():
            pts = sorted(points[key])
            end, prev = -math.inf, None
            for lo, hi, eid in sorted(intervals):
                if lo < end-EPS:
                    error('overlap', f'КЭ {prev} и {eid} наложены на одной оси.')
                if hi > end:
                    end, prev = hi, eid
                idx = bisect.bisect_right(pts, (lo+EPS, math.inf))
                if idx < len(pts) and pts[idx][0] < hi-EPS:
                    error('interior_node', f'Узел {pts[idx][1]} внутри КЭ {eid} не является его концом.')
    for s, t, plane in ((0, 1, 2), (0, 2, 1), (1, 2, 0)):
        horizontal, vertical = defaultdict(list), defaultdict(list)
        for group, axis, other in ((horizontal, s, t), (vertical, t, s)):
            for eid, a, b in segments[axis]:
                p, q = xyz[a], xyz[b]
                lo, hi = sorted((p[axis], q[axis]))
                group[p[plane]].append((lo, hi, p[other], eid))
        for z in horizontal.keys() & vertical.keys():
            for a, b in crossings(horizontal[z], vertical[z]):
                error('crossing', f'КЭ {a} и {b} пересекаются без общего узла.')


def restrained_modes(label, supports, nodes):
    """Ранг направлений, запрещающих движение жёсткого тела в глобальных осях."""
    origin = nodes[supports[0][0]]
    scale = max(1.0, max(math.dist(nodes[k], origin) for k, _ in supports))
    basis = []
    for node, axes in supports:
        x, y, z = ((p-q)/scale for p, q in zip(nodes[node], origin))
        if label == 2:
            rows = ((1,0,z), (0,1,-x), (0,0,1))
        else:
            rows = ((1,0,0,0,z,-y), (0,1,0,-z,0,x), (0,0,1,y,-x,0),
                    (0,0,0,1,0,0), (0,0,0,0,1,0), (0,0,0,0,0,1))
        for axis, row in zip(ACTIVE[label], rows):
            if axis not in axes:
                continue
            for vec in basis:
                projection = sum(a*b for a, b in zip(row, vec))
                row = [a - projection*b for a, b in zip(row, vec)]
            norm = math.hypot(*row)
            if norm > 1e-10:
                basis.append([a/norm for a in row])
                if len(basis) == len(rows):
                    return len(rows)
    return len(basis)


def audit(obj):
    """Структурные ошибки формата прерывают аудит. Диагностика модели собирается по кодам."""
    label = obj.get('systemLabel')
    require(type(label) is int and label in ACTIVE, "Нужен systemLabel 2 или 5.")
    units = obj.get("units", {})
    require(isinstance(units, dict) and units.get("geometry", 0) == 0,
            "Для аудита нужны координаты в метрах.")
    if "tables" in obj and "nodes" not in obj:
        require(isinstance(obj["tables"], dict), "Некорректный результат inspect.")
        obj = obj["tables"]
    if "selfWeight" in obj:
        w = obj["selfWeight"]
        require(number(w) and w > 0, "Некорректный selfWeight.")
    errors, warnings = [], []
    counts = defaultdict(int)

    def issue(severity, code, message):
        counts[severity] += 1
        target = errors if severity == 'error' else warnings
        if len(target) < 100:
            target.append(dict(code=code, message=message))

    def error(code, message):
        issue('error', code, message)

    def warn(code, message):
        issue('warning', code, message)

    def rows(name, width, limit):
        data = obj.get(name)
        require(isinstance(data, list) and len(data) <= limit,
                f'Ожидается таблица {name}, не более {limit} строк.')
        used = set()
        for idx, row in enumerate(data, 1):
            require(isinstance(row, list) and len(row) == width and int_id(row[0]),
                    f'Неверная ширина или номер строки {idx} таблицы {name}.')
            if row[0] in used:
                error('duplicate_id', f'В таблице {name} повторяется номер {row[0]}.')
                continue
            used.add(row[0])
            yield row

    nodes, near = {}, {}
    offsets = list(product((-1, 0, 1), repeat=3))
    for node, x, y, z in rows('nodes', 4, MAX_NODES):
        pt = (x, y, z)
        require(all(number(v) and abs(v) <= 1e9 for v in pt), f'Некорректные координаты узла {node}.')
        if label == 2 and abs(y) > EPS:
            error('out_of_plane', f'Плоская рама, но узел {node} вне XZ.')
        cell = tuple(math.floor(v/EPS) for v in pt)
        cx, cy, cz = cell
        for dx, dy, dz in offsets:
            found = near.get((cx+dx, cy+dy, cz+dz))
            if found is not None and math.dist(nodes[found], pt) <= EPS:
                error('coincident_nodes', f'Совпадают узлы {found} и {node}.')
                break
        nodes[node] = pt
        near[cell] = node
    if not nodes:
        error('no_nodes', 'Модель без узлов.')

    catalog = set()
    for row in rows("stiffnesses", 9, 1000):
        if not section_valid(row):
            error("invalid_section", f"Неполная строка жёсткости {row[0]}.")
        catalog.add(row[0])
    if not catalog:
        error('no_sections', 'Каталог жёсткостей пуст.')

    elements, pairs, graph = set(), {}, defaultdict(set)
    segments = [[], [], []]
    skew = lengths = 0
    min_len, max_len, sum_len = math.inf, 0.0, 0.0
    for eid, kind, pair in rows("elements", 3, MAX_ELEMENTS):
        elements.add(eid)
        if type(kind) is not int or kind != 10:
            error('unsupported_type', f'КЭ {eid} не является стержнем типа 10.')
            continue
        if not isinstance(pair, str) or not re.fullmatch(r'\s*[1-9]\d{0,9}\s*,\s*[1-9]\d{0,9}\s*', pair):
            error('invalid_endpoints', f'КЭ {eid} требует двух номеров узлов через запятую.')
            continue
        a, b = map(int, pair.split(","))
        if a not in nodes or b not in nodes:
            error('unknown_node', f'КЭ {eid} ссылается на отсутствующий узел.')
            continue
        key = (min(a,b), max(a,b))
        if key in pairs:
            error('duplicate_element', f'КЭ {pairs[key]} и {eid} имеют одни и те же концы.')
            continue
        pairs[key] = eid
        p, q = nodes[a], nodes[b]
        length = math.dist(p, q)
        if length <= EPS:
            error('zero_length', f'КЭ {eid} имеет нулевую длину в пределах допуска.')
            continue
        if length < 1e-5:
            warn('short_member', f'КЭ {eid} короче 0,00001 м.')
        graph[a].add(b)
        graph[b].add(a)
        lengths += 1
        min_len, max_len = min(min_len, length), max(max_len, length)
        sum_len += length
        dim = [i for i in range(3) if abs(p[i] - q[i]) > EPS]
        if len(dim) == 1:
            segments[dim[0]].append((eid, a, b))
        else:
            skew += 1
    if not elements:
        error('no_elements', 'Модель без стержней.')
    if skew:
        warn('partial_intersection_check', f'Наклонных стержней {skew}. Пересечения с ними не проверены.')
    orthogonal_checks(nodes, segments, error)

    assigned, used_sections = set(), set()
    for eid, section in rows("assignments", 2, MAX_ELEMENTS):
        if eid not in elements:
            error('unknown_element', f'Назначение для отсутствующего КЭ {eid}.')
        if not int_id(section) or section not in catalog:
            error('unknown_section', f'У КЭ {eid} отсутствует допустимая жёсткость.')
        else:
            assigned.add(eid)
            used_sections.add(section)
    for eid in sorted(elements - assigned):
        error('missing_assignment', f'У КЭ {eid} нет назначения.')
    for sid in sorted(catalog - used_sections):
        warn('unused_section', f'Жёсткость {sid} не используется.')

    restraints = {}
    for row in rows('restraints', 8, MAX_NODES):
        node = row[0]
        if node not in nodes:
            error('unknown_support', f'Закреплён отсутствующий узел {node}.')
            continue
        axes = set()
        for dof, value in zip(DOFS, row[1:]):
            if value is None or value == '':
                continue
            if not (type(value) is int and value == 1 or value == '1'):
                error('invalid_restraint', f'Узел {node}, связь {dof} должна быть 1 либо пустой.')
            elif dof not in ACTIVE[label]:
                error('inactive_dof', f'Узел {node}, неактивная связь {dof}.')
            else:
                axes.add(dof)
        if axes:
            restraints[node] = axes
    isolated = sorted(nodes.keys() - graph.keys())
    for node in isolated:
        error('isolated_node', f'Узел {node} не входит ни в один непустой стержень.')
    components = 0
    seen = set()
    for seed in graph:
        if seed in seen:
            continue
        components += 1
        todo = [seed]
        seen.add(seed)
        fixed, supports = set(), []
        while todo:
            curr = todo.pop()
            if curr in restraints:
                fixed.update(restraints[curr])
                supports.append((curr, restraints[curr]))
            for adjacent in graph[curr]:
                if adjacent not in seen:
                    todo.append(adjacent)
                    seen.add(adjacent)
        free = [axis for axis in ACTIVE[label] if len(axis) == 1 and axis not in fixed]
        if free:
            error('free_component', f'Компонента от узла {seed} без поступательных связей по {", ".join(free)}.')
        elif restrained_modes(label, supports, nodes) < len(ACTIVE[label]):
            error('rigid_motion', f'В компоненте от узла {seed} заданные связи допускают поворот как жёсткого тела.')
    if components > 1:
        warn('disconnected', f'Отдельных компонент стержней {components}.')
    report = dict(status='error' if errors else 'ok', systemLabel=label,
                  nodeCount=len(nodes), elementCount=len(elements), supportCount=len(restraints),
                  componentCount=components, isolatedCount=len(isolated), skewCount=skew,
                  lengthsM=dict(min=min_len if lengths else None, max=max_len if lengths else None,
                                total=sum_len, count=lengths),
                  errorCount=counts['error'], warningCount=counts['warning'],
                  errors=errors, warnings=warnings, note=LIMIT_NOTE)
    return report


def run(argv):
    if len(argv) == 2 and argv[0] == "audit":
        return audit(read_json(Path(argv[1])))
    require(len(argv) == 3 and argv[0] == "build",
            'Ожидается grid.py build <grid.json> <новый каталог> или grid.py audit <model.json>.')
    target = Path(argv[2])
    require(not target.exists(), f'Каталог уже существует. Выберите новый путь вместо {target}.')
    model, groups = build(read_json(Path(argv[1])))
    report = audit(model)
    if report["status"] != "ok":
        return report
    target.mkdir(parents=True, exist_ok=False)
    paths = {}
    for key, obj in (("model", model), ("groups", groups), ("audit", report)):
        path = target / (key + ".json")
        with path.open("x", encoding="utf-8") as file:
            json.dump(obj, file, ensure_ascii=False, allow_nan=False, separators=(",", ":"))
            file.write("\n")
        paths[key] = str(path.resolve())
    return dict(report, files=paths)


def main():
    try:
        result = run(sys.argv[1:])
    except (ValueError, OSError, TypeError, RecursionError, OverflowError) as err:
        result = dict(status='error', message=str(err))
    print(json.dumps(result, ensure_ascii=True, allow_nan=False, separators=(",", ":")))
    return 0 if result["status"] == "ok" else 1


if __name__ == "__main__":
    sys.exit(main())
