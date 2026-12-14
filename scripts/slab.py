"""Ортогональные сетки плит КЭ 11, признак схемы 3. Python 3.10+."""
from __future__ import annotations

import bisect
import json
import math
import re
import sys
from collections import defaultdict
from pathlib import Path

from grid import (DOFS, EPS, LIMIT_NOTE, MAX_ELEMENTS, MAX_NODES, check_keys,
                  int_id, number, read_json, require, section_valid)


SIDES = ("left", "right", "bottom", "top")
ACTIVE = ("Z", "UX", "UY")


def support(dofs):
    if dofs == 'pinned':
        return {"Z"}
    if dofs == 'fixed':
        return set(ACTIVE)
    require(isinstance(dofs, list) and all(d in ACTIVE for d in dofs)
            and len(dofs) == len(set(dofs)), "Допустимы связи Z, UX и UY.")
    return set(dofs)


def coordinate_list(values, field):
    if isinstance(values, dict):
        check_keys(values, ["spans"], ["origin", "divisions"])
        spans = values["spans"]
        require(isinstance(spans, list) and 1 <= len(spans) <= 500, f"Нужны пролёты {field}.")
        origin, n = values.get("origin", 0), values.get("divisions", 1)
        if isinstance(n, int):
            n = [n] * len(spans)
        require(number(origin) and isinstance(n, list) and len(n) == len(spans)
                and all(int_id(k) and k <= 500 for k in n) and sum(n) <= 1000,
                f"Проверьте начало оси и разбивку {field}.")
        values = [origin]
        for width, k in zip(spans, n):
            require(number(width) and width > 0, f"Проверьте пролёты {field}.")
            start = values[-1]
            values.extend(round(start + width*j/k, 9) for j in range(1, k+1))
    require(isinstance(values, list) and 2 <= len(values) <= 1001 and
            all(number(v) and abs(v) <= 1e7 for v in values) and
            all(b-a >= 1e-5 for a, b in zip(values, values[1:])),
            f"Проверьте координаты {field}. Требуется возрастание с шагом от 0,00001 м.")
    return values


def ij_range(pair, last):
    require(isinstance(pair, list) and len(pair) == 2 and all(int_id(i) for i in pair)
            and pair[0] <= pair[1] < last, f"Недопустимый диапазон ячеек {pair!r}.")
    return range(pair[0], pair[1]+1)


def build(plan):
    check_keys(plan, ["systemLabel", "x", "y", "stiffnesses", "supports"],
               ["description", "loadValues", "selfWeight", "openings"])
    require(type(plan["systemLabel"]) is int and plan["systemLabel"] == 3, "Требуется признак схемы 3.")
    x, y = (coordinate_list(plan[a], a) for a in ("x", "y"))
    nx, ny = len(x), len(y)
    require(nx*ny <= MAX_NODES and (nx-1)*(ny-1) <= MAX_ELEMENTS,
            f"До удаления отверстий допускается до {MAX_NODES} узлов и {MAX_ELEMENTS} КЭ.")
    catalog = plan["stiffnesses"]
    require(isinstance(catalog, list) and len(catalog) == 1 and section_valid(catalog[0])
            and catalog[0][0] == 1 and "PLATE_END" in catalog[0][4],
            "Требуется одна полная строка жёсткости плиты с номером 1.")
    mode, description = plan.get('loadValues', 0), plan.get('description', 'Плита КЭ 11')
    require(type(mode) is int and mode in (0, 1), "loadValues должен быть 0 или 1.")
    require(isinstance(description, str) and len(description.encode('utf-16-le')) <= 510
            and '\0' not in description, "Допустимо описание до 255 символов UTF-16.")
    omitted = set()
    openings = plan.get("openings", [])
    require(isinstance(openings, list) and len(openings) <= 300, "Допустимо до 300 прямоугольных вырезов.")
    for cut in openings:
        check_keys(cut, ["i", "j"])
        for j in ij_range(cut["j"], ny):
            for i in ij_range(cut["i"], nx):
                require((i, j) not in omitted, "Вырезы перекрывают одну и ту же ячейку.")
                omitted.add((i, j))
    cells, vertices = [], set()
    for j in range(1, ny):
        for i in range(1, nx):
            if (i, j) in omitted:
                continue
            corners = [(i, j), (i+1, j), (i, j+1), (i+1, j+1)]
            cells.append((i, j, corners))
            vertices.update(corners)
    require(cells, "Вырезы удалили всю плиту.")
    ref, nodes = {}, []
    edges = {k: [] for k in SIDES}
    axes_x = [dict(index=i, coordinate=q, nodes=[]) for i, q in enumerate(x, 1)]
    axes_y = [dict(index=j, coordinate=q, nodes=[]) for j, q in enumerate(y, 1)]
    joints = []
    for i, j in sorted(vertices, key=lambda a: (a[1], a[0])):
        node = ref[i, j] = len(nodes)+1
        nodes.append([node, x[i-1], y[j-1], 0])
        axes_x[i-1]['nodes'].append(node)
        axes_y[j-1]['nodes'].append(node)
        joints.append(dict(node=node, i=i, j=j))
        for side, valid in zip(SIDES, (i == 1, i == nx, j == 1, j == ny)):
            if valid:
                edges[side].append(node)
    elems, cell_map, assignments = [], [], []
    count = defaultdict(int)
    for i, j, corners in cells:
        eid = len(elems) + 1
        ids = [ref[c] for c in corners]
        elems.append([eid, 11, ', '.join(map(str, ids))])
        assignments.append([eid, 1])
        cell_map.append(dict(i=i, j=j, element=eid, nodes=ids))
        for a,b in ((0,1), (1,3), (3,2), (2,0)):
            count[tuple(sorted((ids[a], ids[b])))] += 1
    boundary = sorted({n for pair, times in count.items() if times == 1 for n in pair})
    options = plan['supports']
    check_keys(options, [], ("edges", "nodes"))
    edge_dofs = options.get('edges', {})
    check_keys(edge_dofs, [], SIDES)
    node_dofs = defaultdict(set)
    for side, value in edge_dofs.items():
        flags = support(value)
        require(not flags or edges[side], f"На границе {side} нет узлов.")
        for n in edges[side]:
            node_dofs[n].update(flags)
    overrides = options.get("nodes", [])
    require(isinstance(overrides, list), "supports.nodes должен быть массивом.")
    used = set()
    for value in overrides:
        check_keys(value, ["i", "j", "dofs"])
        key = value["i"], value["j"]
        require(all(int_id(k) for k in key) and key in ref and key not in used,
                f"Неверная или повторная позиция опоры {key}.")
        used.add(key)
        node_dofs[ref[key]] = support(value["dofs"])
    restraints = [[n, *(1 if axis in mask else None for axis in DOFS)]
                  for n, mask in sorted(node_dofs.items()) if mask]
    require(restraints, "Не задано ни одной опоры.")
    model = dict(systemLabel=3, description=description, loadValues=mode, nodes=nodes,
                 elements=elems, restraints=restraints, assignments=assignments, stiffnesses=catalog)
    if "selfWeight" in plan:
        w = plan["selfWeight"]
        require(number(w) and 1e-37 <= w <= 3e38, "selfWeight должен быть положительным числом.")
        model["selfWeight"] = w
    groups = dict(systemLabel=3, axesX=axes_x, axesY=axes_y, joints=joints, cells=cell_map,
                  plates=[e[0] for e in elems], edges=edges, boundary=boundary,
                  supports=[r[0] for r in restraints], openings=openings)
    return model, groups



def overlaps(rects):
    """Пересечение внутренностей прямоугольников, O(n log n) с деревьями Фенвика."""
    if not rects:
        return
    ys = sorted({q for _, _, lo, hi, _ in rects for q in (lo, hi)})
    index = {x:i+1 for i, x in enumerate(ys)}
    starts, ends = [0]*(len(ys)+1), [0]*(len(ys)+1)

    def update(tree, i, v):
        while i < len(tree):
            tree[i] += v
            i += i & -i

    def prefix(tree, i):
        acc = 0
        while i:
            acc += tree[i]
            i -= i & -i
        return acc

    events = [(x, delta, lo, hi, eid) for left, right, lo, hi, eid in rects
              for x, delta in ((left,1), (right,-1))]
    for _, delta, lo, hi, eid in sorted(events):
        if delta > 0 and prefix(starts, index[hi]-1) > prefix(ends, index[lo]):
            yield eid
        update(starts, index[lo], delta)
        update(ends, index[hi], delta)


def support_rank(supports, nodes):
    if not supports:
        return 0
    x0, y0 = nodes[supports[0][0]]
    scale = max(1.0, max(math.dist(nodes[k], (x0,y0)) for k, _ in supports))
    basis = []
    for node, axes in supports:
        x, y = nodes[node]
        for axis, vector in zip(ACTIVE, ((1,(y-y0)/scale,-(x-x0)/scale), (0,1,0), (0,0,1))):
            if axis not in axes:
                continue
            for row in basis:
                factor = sum(a*b for a, b in zip(vector, row))
                vector = [a-factor*b for a,b in zip(vector, row)]
            size = math.hypot(*vector)
            if size > 1e-10:
                basis.append([a/size for a in vector])
                if len(basis) == 3:
                    return 3
    return len(basis)


def audit(obj):
    label = obj.get("systemLabel")
    require(type(label) is int and label == 3, "Ожидается признак схемы 3.")
    units = obj.get("units", {})
    require(isinstance(units, dict) and units.get("geometry", 0) == 0,
            "Для аудита нужны координаты в метрах.")
    if "tables" in obj and "nodes" not in obj:
        obj = obj['tables']
        require(isinstance(obj, dict), "Нет таблиц inspect.")
    if 'selfWeight' in obj:
        require(number(obj['selfWeight']) and obj['selfWeight'] > 0, "Некорректный selfWeight.")
    errors, warnings = [], []
    count = 0

    def error(code, message):
        nonlocal count
        count += 1
        if len(errors) < 100:
            errors.append(dict(code=code, message=message))

    def rows(name, width, limit):
        data = obj.get(name)
        require(isinstance(data, list) and len(data) <= limit,
                f'Ожидается таблица {name}, не более {limit} строк.')
        used = set()
        for idx, row in enumerate(data, 1):
            require(isinstance(row, list) and len(row) == width and int_id(row[0]),
                    f'Неверная ширина или номер строки {idx} таблицы {name}.')
            if row[0] in used:
                error('duplicate_id', f'Повтор номера {row[0]} в таблице {name}.')
                continue
            used.add(row[0])
            yield row

    nodes, near = {}, {}
    points = [defaultdict(list), defaultdict(list)]
    for node,x,y,z in rows('nodes', 4, MAX_NODES):
        require(all(number(v) and abs(v) <= 1e9 for v in (x,y,z)),
                f"Неверные координаты узла {node}.")
        if abs(z) > EPS:
            error('out_of_plane', f'Узел {node} вне плоскости XY.')
        p = round(x,7), round(y,7)
        if p in near:
            error('coincident_nodes', f'Узлы {node} и {near[p]} совпадают.')
        nodes[node], near[p] = p, node
        for axis in (0,1):
            points[axis][p[1-axis]].append((p[axis],node))
    for group in points:
        for line in group.values():
            line.sort()
    if not nodes:
        error('no_nodes','Модель без узлов.')

    catalog = set()
    for row in rows("stiffnesses", 9, 1000):
        if not section_valid(row) or "PLATE_END" not in row[4]:
            error('invalid_section',f'Некорректная строка жёсткости плиты {row[0]}.')
        catalog.add(row[0])
    if not catalog:
        error('no_sections','Пустой каталог жёсткостей.')

    elements, used_nodes, element_nodes, seen_cells = set(), set(), {}, {}
    edge_owners, graph = defaultdict(list), defaultdict(set)
    rectangles, areas = [], []
    for eid, kind, pair in rows("elements", 3, MAX_ELEMENTS):
        elements.add(eid)
        if type(kind) is not int or kind != 11:
            error('unsupported_type', f'КЭ {eid} не относится к типу 11.')
            continue
        if not isinstance(pair, str) or not re.fullmatch(r'\s*[1-9]\d{0,9}(\s*,\s*[1-9]\d{0,9}){3}\s*', pair):
            error('invalid_nodes', f'КЭ {eid} требует четырёх номеров узлов через запятую.')
            continue
        ids = tuple(map(int,pair.split(',')))
        if len(set(ids)) != 4 or any(n not in nodes for n in ids):
            error('invalid_nodes', f'КЭ {eid} ссылается на отсутствующий или повторяющийся узел.')
            continue
        signature = tuple(sorted(ids))
        if signature in seen_cells:
            error('duplicate_element',f'Набор узлов КЭ {eid} совпадает с КЭ {seen_cells[signature]}.')
            continue
        seen_cells[signature] = eid
        (x0,y0),(x1,ya),(xa,y1),(xb,yb) = [nodes[n] for n in ids]
        if x1-x0 <= EPS or y1-y0 <= EPS or (ya,xa,xb,yb) != (y0,x0,x1,y1):
            error('order_or_shape',f'КЭ {eid} требует порядок ЛН, ПН, ЛВ, ПВ и ненулевые размеры по X и Y.')
            continue
        if min(x1-x0, y1-y0) < 1e-5:
            error('short_side', f'Сторона КЭ {eid} короче 0,00001 м.')
        rectangles.append((x0,x1,y0,y1,eid))
        areas.append((x1-x0)*(y1-y0))
        used_nodes.update(ids)
        graph[eid] = set()
        element_nodes[eid] = ids
        for a,b,axis in ((0,1,0),(2,3,0),(0,2,1),(1,3,1)):
            key = tuple(sorted((ids[a], ids[b])))
            edge_owners[key].append(eid)
            p, q = nodes[ids[a]], nodes[ids[b]]
            line = points[axis][p[1-axis]]
            idx = bisect.bisect_right(line, (p[axis]+EPS, math.inf))
            if idx < len(line) and line[idx][0] < q[axis]-EPS:
                error('hanging_node', f'Узел {line[idx][1]} внутри стороны КЭ {eid}.')
    if not elements:
        error('no_elements', 'Плита без элементов.')
    for eid in overlaps(rectangles):
        error('overlap', f'Внутренняя область КЭ {eid} пересекает другую ячейку.')
    for edge, owners in edge_owners.items():
        if len(owners) > 2:
            error('nonmanifold_edge', f'Сторона {edge} принадлежит более чем двум ячейкам.')
        elif len(owners) == 2:
            a, b = owners
            graph[a].add(b)
            graph[b].add(a)
    for node in sorted(nodes.keys()-used_nodes):
        error('isolated_node', f'Узел {node} не участвует в ячейках.')
    assigned = set()
    for eid, section in rows("assignments",2,MAX_ELEMENTS):
        if eid not in elements:
            error('unknown_element', f'Отсутствующий КЭ {eid} в назначениях.')
        elif not int_id(section) or section not in catalog:
            error('unknown_section', f'Недопустимая жёсткость у КЭ {eid}.')
        else:
            assigned.add(eid)
    for eid in sorted(elements-assigned):
        error('missing_assignment', f'У КЭ {eid} нет назначения.')
    restraints = {}
    for row in rows('restraints',8,MAX_NODES):
        node = row[0]
        if node not in nodes:
            error('unknown_support', f'Опора в отсутствующем узле {node}.')
            continue
        mask = set()
        for axis,v in zip(DOFS, row[1:]):
            if v is None or v == '':
                continue
            if axis not in ACTIVE or not (type(v) is int and v == 1 or v == '1'):
                error('invalid_restraint', f'Неверная связь {axis} у узла {node}.')
            else:
                mask.add(axis)
        if mask:
            restraints[node] = mask
    visited, shared = set(), set()
    components = 0
    for seed in graph:
        if seed in visited:
            continue
        components += 1
        visited.add(seed)
        points = set()
        todo = [seed]
        while todo:
            curr = todo.pop()
            points.update(element_nodes[curr])
            for other in graph[curr]:
                if other not in visited:
                    todo.append(other)
                    visited.add(other)
        if not shared.isdisjoint(points):
            error('corner_only', f'Компонента от КЭ {seed} касается другой только вершинами.')
        shared.update(points)
        supports = [(n,restraints[n]) for n in points if n in restraints]
        if support_rank(supports,nodes) < 3:
            error('free_component', f'Связи компоненты от КЭ {seed} не исключают перемещения как жёсткого тела.')
    if components > 1:
        warnings.append(dict(code='disconnected',message=f'Раздельных компонент по сторонам КЭ {components}.'))
    return dict(status='error' if errors else 'ok', systemLabel=3, nodeCount=len(nodes),
                elementCount=len(elements), supportCount=len(restraints), componentCount=components,
                areaM2=math.fsum(areas), isolatedCount=len(nodes.keys()-used_nodes),
                errorCount=count, warningCount=len(warnings), errors=errors,
                warnings=warnings, note=LIMIT_NOTE)


def run(argv):
    if len(argv) == 2 and argv[0] == "audit":
        return audit(read_json(Path(argv[1])))
    require(len(argv) == 3 and argv[0] == "build",
            'Ожидается slab.py build <slab.json> <новый каталог> или slab.py audit <model.json>.')
    target = Path(argv[2])
    require(not target.exists(), f'Каталог уже существует. Выберите новый путь вместо {target}.')
    model, groups = build(read_json(Path(argv[1])))
    report = audit(model)
    if report["status"] != "ok":
        return report
    target.mkdir(parents=True, exist_ok=False)
    paths = {}
    for key, obj in (("model",model), ("groups",groups), ("audit",report)):
        path = target / (key+".json")
        with path.open("x", encoding="utf-8") as file:
            json.dump(obj,file,ensure_ascii=False,allow_nan=False,separators=(",",":"))
            file.write("\n")
        paths[key] = str(path.resolve())
    return dict(report, files=paths)


def main():
    try:
        result = run(sys.argv[1:])
    except (ValueError, OSError, TypeError, RecursionError, OverflowError) as err:
        result = dict(status='error', message=str(err))
    print(json.dumps(result,ensure_ascii=True,allow_nan=False,separators=(",",":")))
    return 0 if result["status"] == "ok" else 1


if __name__ == "__main__":
    sys.exit(main())
