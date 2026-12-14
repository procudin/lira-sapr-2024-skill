"""Автономные проверки геометрии, связей и групп стержневых рам."""
import json
from pathlib import Path
import random
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import grid


def example(label=2):
    return grid.read_json(ROOT / "references" / f"grid-{label}.json")


def bars(points, connections, label=2):
    # Заделка первого узла по X, Z, UY в плоскости или по всем шести осям в пространстве.
    fixed = [1, None, 1, None, 1, None, None] if label == 2 else [1] * 6 + [None]
    return dict(systemLabel=label,
                nodes=[[i, *xyz] for i, xyz in enumerate(points, 1)],
                elements=[[i, 10, f"{a}, {b}"] for i, (a, b) in enumerate(connections, 1)],
                restraints=[[1, *fixed]], assignments=[[i+1, 1] for i in range(len(connections))],
                stiffnesses=example()["stiffnesses"])


def cantilever():
    return bars([(0, 0, 0), (3, 0, 0)], [(1, 2)])


class TestGrid(unittest.TestCase):
    def assert_errors(self, model, *codes):
        report = grid.audit(model)
        self.assertEqual(report["status"], "error")
        self.assertLessEqual(set(codes), {e["code"] for e in report["errors"]}, report)
        return report

    def test_two_storey_frames_and_member_groups(self):
        """Разбиение колонн и ригелей сохраняет длины, связи узлов и группы этажей."""
        # Два этажа по 3 м, пролёты X по 4 и 6 м, в пространстве ещё 5 м по Y.
        # Длины кратны 0,5 м и представимы точно. В каждом этаже считаем все линии ригелей.
        for label, nodes, count, length in [(2, 18, 19, 3*6 + 2*10), (5, 32, 40, 6*6 + 2*(2*10 + 3*5))]:
            with self.subTest(system=label):
                model, groups = grid.build(example(label))
                report = grid.audit({"tables": model, "systemLabel": label, "units": {"geometry": 0}})
                self.assertEqual(report["status"], "ok")
                self.assertEqual((report["nodeCount"], report["elementCount"], report["lengthsM"]["total"]),
                                 (nodes, count, length))
                self.assertEqual(sorted(groups["columns"] + groups["beamsX"] + groups["beamsY"]),
                                 list(range(1, count + 1)))
                self.assertEqual(sorted(e for g in groups["members"] for e in g["elements"]),
                                 list(range(1, count + 1)))
                for group in groups["members"]:
                    path = group["nodes"]
                    for eid, a, b in zip(group["elements"], path[:-1], path[1:], strict=True):
                        self.assertEqual(model["elements"][eid-1], [eid, 10, f"{a}, {b}"])
                        self.assertEqual(model["assignments"][eid-1], [eid, group["section"]])
                        self.assertIn(eid, groups["levels"][group["level"]][group["kind"]])
                for d, key in enumerate(("axesX", "axesY"), 1):
                    for axis in groups[key]:
                        self.assertEqual(sorted(axis["nodes"]), [r[0] for r in model["nodes"]
                                                                if r[d] == axis["coordinate"]])

    def test_storey_sections_and_base_overrides(self):
        """У смещённой рамы 3 × 2 оси, в узле 2 шарнир, а в узле 4 опоры нет."""
        params = example(5)
        extra = params["stiffnesses"][0].copy()
        extra[0], extra[2] = 2, "#223344"
        params["stiffnesses"].append(extra)
        params["sections"].update(columns=[1, 2], beamsX=2)
        params["supports"] = dict(default="fixed", overrides=[dict(i=2, j=1, dofs="pinned"),
                                                              dict(i=1, j=2, dofs=[])])
        params["origin"] = [-11, -2.25, 3.2]
        model, groups = grid.build(params)
        self.assertEqual(model["nodes"][0], [1, -11, -2.25, 3.2])
        self.assertEqual(groups["supports"], [1, 2, 3, 5, 6])
        pinned = [1, 1, 1, None, None, None, None]
        fixed = [1, 1, 1, 1, 1, 1, None]
        self.assertEqual(model["restraints"], [[n, *(pinned if n == 2 else fixed)] for n in (1, 2, 3, 5, 6)])
        for group in groups["members"]:
            expected = {"columns": group["level"], "beamsX": 2, "beamsY": 1}[group["kind"]]
            self.assertEqual(group["section"], expected)
            for eid in group["elements"]:
                self.assertEqual(model["assignments"][eid-1], [eid, expected])
        self.assertEqual(grid.audit(model)["status"], "ok")

    def test_single_cantilever_length(self):
        """Консоль вдоль X от 0 до 3 м образует одну закреплённую компоненту."""
        report = grid.audit(cantilever())
        self.assertEqual(report["status"], "ok")
        self.assertEqual(report["lengthsM"], dict(min=3, max=3, count=1, total=3))
        self.assertEqual(report["componentCount"], 1)

    def test_free_member_and_isolated_node(self):
        """Незакреплённый стержень и отдельный узел дают две разные ошибки."""
        model = bars([(0, 0, 0), (3, 0, 0), (5, 0, 0), (8, 0, 0), (10, 0, 0)], [(1, 2), (3, 4)])
        report = self.assert_errors(model, "isolated_node", "free_component")
        self.assertEqual((report["componentCount"], report["isolatedCount"]), (2, 1))

    def test_plane_rotation_about_pin(self):
        """Дополнительная связь Z на правом конце исключает поворот балки вокруг Y."""
        model = cantilever()
        model["restraints"] = [[1, 1, None, 1, None, None, None, None]]
        self.assert_errors(model, "rigid_motion")
        model["restraints"].append([2, None, None, 1, None, None, None, None])
        self.assertEqual(grid.audit(model)["status"], "ok")

    def test_space_rotation_about_two_pins(self):
        """Две шарнирные опоры на X допускают поворот до закрепления Z вне оси."""
        model = bars([(0, 0, 0), (1, 0, 0), (0, 1, 0)], [(1, 2), (1, 3)], 5)
        model["restraints"] = [[i, 1, 1, 1, None, None, None, None] for i in (1, 2)]
        self.assert_errors(model, "rigid_motion")
        model["restraints"].append([3, None, None, 1, None, None, None, None])
        self.assertEqual(grid.audit(model)["status"], "ok")

    def test_node_coincidence_threshold(self):
        """Концы стержня на расстоянии до 10⁻⁷ м включительно считаются совпавшими."""
        for dx in (0, 4e-8, 1e-7):
            with self.subTest(dx_m=dx):
                self.assert_errors(bars([(0, 0, 0), (dx, 0, 0)], [(1, 2)]), "zero_length", "coincident_nodes")
        report = grid.audit(bars([(0, 0, 0), (2e-7, 0, 0)], [(1, 2)]))
        self.assertEqual(report["status"], "ok")
        self.assertEqual([w["code"] for w in report["warnings"]], ["short_member"])

    def test_corrupt_cantilever_rows(self):
        """Аудит различает дубли, неверные ссылки, неполные жёсткости и ошибки связей в XZ."""
        for field, value, code in [
            ("elements", [[1, 10, "1, 2"], [2, 10, "2, 1"]], "duplicate_element"),
            ("nodes", [[1, 0, 0, 0], [2, 3, 0, 0], [2, 9, 0, 0]], "duplicate_id"),
            ("assignments", [], "missing_assignment"),
            ("assignments", [[1, 2]], "unknown_section"),
            ("assignments", [[42, 1]], "unknown_element"),
            ("elements", [[1, 10, "1, 99"]], "unknown_node"),
            ("elements", [[1, 44, "1, 2"]], "unsupported_type"),
            ("stiffnesses", [[1, 0, None, None, "", None, None, None, None]], "invalid_section"),
            ("restraints", [[1, 1, 1, 1, None, None, None, None]], "inactive_dof"),
            ("restraints", [[1, True, None, 1, None, None, None, None]], "invalid_restraint"),
            ("restraints", [[2, 1, None, None, None, None, None, None]], "free_component"),
            ("restraints", [[3, 1, None, 1, None, 1, None, None]], "unknown_support"),
        ]:
            with self.subTest(field=field, value=value):
                model = cantilever()
                model[field] = value
                self.assert_errors(model, code)

    def test_collinear_overlap_and_unsplit_joint(self):
        """Стержень внутри другого и примыкание к его середине требуют разбиения."""
        self.assert_errors(bars([(0, 0, 0), (4, 0, 0), (2, 0, 0), (3, 0, 0)],
                                [(1, 2), (3, 4)]), "overlap")
        self.assert_errors(bars([(0, 0, 0), (4, 0, 0), (2, 0, 0), (2, 0, 1)],
                                [(1, 2), (3, 4)]), "interior_node")

    def test_crossing_in_three_coordinate_planes(self):
        """Пересечение без узла исчезает при смещении одного стержня на 0,75 м из плоскости."""
        for a, b, normal in [(0, 1, 2), (0, 2, 1), (1, 2, 0)]:
            p = [[0, 0, 0] for _ in range(4)]
            p[0][a], p[1][a], p[2][b], p[3][b] = -1, 1, -2, 2
            model = bars(p, [(1, 2), (3, 4)], 5)
            model["restraints"].append([3, 1, 1, 1, 1, 1, 1, None])
            self.assert_errors(model, "crossing")
            model["nodes"][2][normal+1] = model["nodes"][3][normal+1] = 0.75
            self.assertEqual(grid.audit(model)["status"], "ok")

    def test_crossings_against_pairwise_reference(self):
        """Для каждого пересечённого стержня найдена пара с пересечением внутри обоих отрезков."""
        rnd = random.Random(7)

        def lines(n):
            return [(*sorted(rnd.sample(range(-10, 11), 2)), rnd.randrange(-10, 11), j) for j in range(n)]

        for _ in range(80):
            horizontal, vertical = lines(35), lines(23)
            pairs = {(j, i) for low, high, x, i in vertical for a, b, y, j in horizontal
                     if a < x < b and low < y < high}
            found = list(grid.crossings(horizontal, vertical))
            self.assertLessEqual(set(found), pairs)
            self.assertEqual({i for _, i in found}, {i for _, i in pairs})

    def test_invalid_frame_parameters(self):
        """Построение рамы XZ указывает ошибку конкретного параметра сетки или нагрузки."""
        for key, value, reason in [
            ("systemLabel", 6, "признаки 2 и 5"), ("spansX", [], "spansX должен содержать"),
            ("spansY", [1], "Неизвестные поля .*spansY"), ("heights", [-1], "Недопустимый шаг в heights"),
            ("supports", [], "Не задано ни одной опоры"), ("supports", ["Y"], "Некорректные связи .*Y"),
            ("divisions", {"columns": -1}, r"divisions\.columns — целое"),
            ("divisions", {"beamsX": [1]}, r"divisions\.beamsX .*или 2 таких"),
            ("sections", {"columns": 2, "beamsX": 1}, r"sections\.columns — целое 1…1"),
            ("selfWeight", True, "selfWeight должен быть положительным числом"),
            ("selfWeight", "1,1", "selfWeight должен быть положительным числом"),
            ("spansX", [float("inf")], "Недопустимый шаг в spansX"),
            ("description", "я"*256, "до 255 символов"), ("loadValues", False, "loadValues должен быть 0 или 1"),
            ("origin", [0, 1, 0], "Y должен быть нулевым"),
        ]:
            with self.subTest(key=key, value=value), self.assertRaisesRegex(ValueError, reason):
                grid.build({**example(), key: value})

    def test_oversized_space_frame(self):
        """Сетка 500 × 500 пролётов в 500 этажей превышает пределы числа узлов и КЭ."""
        large = example(5)
        large.update(spansX=[4]*500, spansY=[5]*500, heights=[3]*500)
        with self.assertRaisesRegex(ValueError, "Пределы 30000 и 60000"):
            grid.build(large)

    def cli(self, *args, expected):
        cmd = [sys.executable, "-B", "-X", "utf8", ROOT / "scripts" / "grid.py", *args]
        proc = subprocess.run(cmd, capture_output=True)
        self.assertEqual(proc.returncode, expected, proc.stderr)
        return json.loads(proc.stdout)

    def test_cli_no_overwrite(self):
        """Попытка собрать пространственную раму в каталоге плоской сохраняет все исходные файлы."""
        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder) / "build"
            self.assertEqual(self.cli("build", ROOT / "references/grid-2.json", out, expected=0)["status"], "ok")
            saved = {name: (out/name).read_bytes() for name in ("model.json", "groups.json", "audit.json")}
            error = self.cli("build", ROOT / "references/grid-5.json", out, expected=1)
            self.assertEqual(error["status"], "error")
            self.assertIn("Каталог уже существует", error["message"])
            self.assertEqual({name: (out/name).read_bytes() for name in saved}, saved)
            self.assertEqual(self.cli("audit", out/"model.json", expected=0)["elementCount"], 19)

    def test_cli_duplicate_keys_and_missing_assignment(self):
        """Аудит файла отличает повтор ключа nodes от отсутствия жёсткости у КЭ."""
        with tempfile.TemporaryDirectory() as folder:
            path = Path(folder) / "model.json"
            path.write_text('{"nodes":[],"nodes":[]}', encoding="utf-8")
            self.assertIn("Дубликат ключа JSON 'nodes'", self.cli("audit", path, expected=1)["message"])
            path.write_text(json.dumps(dict(cantilever(), assignments=[])), encoding="utf-8")
            self.assertEqual([e["code"] for e in self.cli("audit", path, expected=1)["errors"]], ["missing_assignment"])


if __name__ == "__main__":
    unittest.main()
