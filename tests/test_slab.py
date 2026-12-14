"""Автономные проверки сетки, проёмов и опор прямоугольной плиты."""
import json
from pathlib import Path
import random
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import slab


def plan():
    """Плита 5 × 4 м в XY с шагом 0,5 м и опиранием по Z по контуру."""
    return slab.read_json(ROOT / "references" / "slab.json")


class TestSlab(unittest.TestCase):
    def assert_errors(self, model, *codes):
        report = slab.audit(model)
        self.assertEqual(report["status"], "error")
        self.assertLessEqual(set(codes), {e["code"] for e in report["errors"]}, report)

    def test_uniform_grid_numbering_and_boundary_supports(self):
        """Сетка 10 × 8 ячеек нумеруется вдоль X и опирается на все четыре края."""
        model, groups = slab.build(plan())
        report = slab.audit(model)
        self.assertEqual(report["status"], "ok")
        # Все размеры кратны 0,5 м, площади кратны 0,25 м² и представимы точно.
        self.assertEqual((report["nodeCount"], report["elementCount"], report["areaM2"], report["supportCount"]),
                         (11*9, 10*8, 5*4, 2*(10+8)))
        perimeter = [n for n in range(1, 100) if n <= 11 or n >= 89 or n % 11 in (0, 1)]
        self.assertEqual(groups["boundary"], perimeter)
        self.assertEqual(groups["supports"], perimeter)
        self.assertEqual(model["restraints"], [[n, None, None, 1, None, None, None, None] for n in perimeter])
        for eid, cell in zip(range(1, 81), groups["cells"], strict=True):
            row, col = divmod(eid - 1, 10)
            first = 11*row + col + 1
            corners = [first, first+1, first+11, first+12]
            self.assertEqual((cell["i"], cell["j"], cell["element"], cell["nodes"]), (col+1, row+1, eid, corners))
            self.assertEqual(model["elements"][eid-1], [eid, 11, ", ".join(map(str, corners))])

    def test_irregular_grid_with_support_overrides(self):
        """На неравномерной сетке снята опора узла 9 и добавлена опора узла 12."""
        p = plan()
        p["x"] = {"spans": [2, 4, 3], "origin": -2, "divisions": [1, 2, 4]}
        p["y"] = [-1.5, 0, 3.25]
        p["supports"] = {"edges": {"left": "fixed", "top": ["Z"]},
                         "nodes": [{"i": 4, "j": 2, "dofs": "pinned"}, {"i": 1, "j": 2, "dofs": []}]}
        model, groups = slab.build(p)
        report = slab.audit(dict(systemLabel=3, tables=model, units=dict(geometry=0)))
        self.assertEqual(report["status"], "ok")
        # Площадь в м² по крайним осям. Координаты кратны четверти метра, округления нет.
        self.assertEqual(report["areaM2"], (7 - (-2)) * (3.25 - (-1.5)))
        self.assertEqual([a["coordinate"] for a in groups["axesX"]], [-2, 0, 2, 4, 4.75, 5.5, 6.25, 7])
        supports = [1, 12, *range(17, 25)]
        self.assertEqual(groups["supports"], supports)
        fixed = [None, None, 1, 1, 1, None, None]
        pinned = [None, None, 1, None, None, None, None]
        self.assertEqual(model["restraints"], [[n, *(fixed if n in (1, 17) else pinned)] for n in supports])

    def test_square_opening_and_deleted_support(self):
        """Проём 1 × 1 м удаляет четыре ячейки и центральный узел, где опору задать нельзя."""
        p = plan()
        p["openings"] = [{"i": [3, 4], "j": [4, 5]}]
        model, groups = slab.build(p)
        report = slab.audit(model)
        self.assertEqual(report["status"], "ok")
        self.assertEqual((report["areaM2"], len(model["nodes"]), len(model["elements"])),
                         (5*4 - 1, 99 - 1, 80 - 4))
        self.assertEqual({n[0] for n in model["nodes"]}, {n for c in groups["cells"] for n in c["nodes"]})
        joints = {(v["i"], v["j"]): v["node"] for v in groups["joints"]}
        self.assertNotIn((4, 5), joints)
        # Восемь узлов по краю проёма входят в границу, связи остаются только снаружи.
        rim = [joints[i, j] for i in (3, 4, 5) for j in (4, 5, 6) if (i, j) != (4, 5)]
        self.assertEqual(len(groups["supports"]), 36)
        self.assertCountEqual(groups["boundary"], groups["supports"] + rim)
        p["supports"]["nodes"] = [{"i": 4, "j": 5, "dofs": "pinned"}]
        with self.assertRaisesRegex(ValueError, r"позиция опоры \(4, 5\)"):
            slab.build(p)

    def test_corrupt_first_cell(self):
        """Подмена углов КЭ 11 выявляет перепутанный порядок, повтор узла или дубликат ячейки."""
        for nodes, reason in [("1, 2, 13, 12", "order_or_shape"), ("1, 1, 12, 13", "invalid_nodes"),
                              ("2, 3, 13, 14", "duplicate_element")]:
            with self.subTest(nodes=nodes):
                model, _ = slab.build(plan())
                model["elements"][0][2] = nodes
                self.assert_errors(model, reason)

    def test_widened_first_cell(self):
        """Расширение первого КЭ на соседнюю ячейку создаёт наложение и узел внутри ребра."""
        model, _ = slab.build(plan())
        model["elements"][0][2] = "1, 3, 12, 14"
        self.assert_errors(model, "overlap", "hanging_node")

    def test_rotation_about_supported_edge(self):
        """Опирание по Z вдоль нижней грани допускает свободный поворот плиты вокруг X."""
        p = plan()
        p["supports"] = {"edges": {"bottom": "pinned"}}
        self.assert_errors(slab.build(p)[0], "free_component")

    def test_fixed_node_rejects_horizontal_restraint(self):
        """Заделка плиты связывает Z, UX и UY, а добавление связи X недопустимо."""
        p = plan()
        p["supports"] = {"nodes": [{"i": 4, "j": 2, "dofs": "fixed"}]}
        model, _ = slab.build(p)
        self.assertEqual(model["restraints"], [[15, None, None, 1, 1, 1, None, None]])
        self.assertEqual(slab.audit(model)["status"], "ok")
        model["restraints"][0][1] = 1
        self.assert_errors(model, "invalid_restraint")

    def test_missing_stiffness_and_unused_nodes(self):
        """Аудит различает отсутствующую жёсткость и лишний узел, в том числе совпавший с первым."""
        model, _ = slab.build(plan())
        model["assignments"][0][1] = 2
        model["nodes"].append([100, 8, 8, 0])
        self.assert_errors(model, "unknown_section", "isolated_node")
        model["nodes"][-1] = [100, 0, 0, 0]
        self.assert_errors(model, "coincident_nodes")

    def test_invalid_slab_parameters(self):
        """Построение плиты указывает причину отказа при ошибках сетки, опор и проёмов."""
        for key, value, reason in [
            ("systemLabel", 2, "Требуется признак схемы 3"),
            ("selfWeight", True, "selfWeight должен быть положительным числом"),
            ("x", [1, 0], "координаты x.*возрастание"),
            ("y", {"spans": [2], "divisions": -1}, "разбивку y"),
            ("stiffnesses", [], "одна полная строка жёсткости плиты"),
            ("supports", {"edges": {"top": ["X"]}}, "Допустимы связи Z, UX и UY"),
            ("supports", {}, "Не задано ни одной опоры"),
            ("openings", [{"i": [1, 10], "j": [1, 8]}], "Вырезы удалили всю плиту"),
            ("openings", [{"i": [2, 11], "j": [1, 1]}], r"Недопустимый диапазон ячеек \[2, 11\]"),
            ("openings", [{"i": [3, 4], "j": [2, 2]}]*2, "Вырезы перекрывают одну и ту же ячейку"),
        ]:
            with self.subTest(field=key, value=value), self.assertRaisesRegex(ValueError, reason):
                slab.build({**plan(), key: value})

    def test_overlap_against_pairwise_reference(self):
        """Наложение требует общей площади, касание сторон или углов допустимо."""
        rnd = random.Random(22)
        # В плотных наборах наложение почти неизбежно, поэтому проверяем и отдельные пары.
        for size in [25] * 100 + [2] * 40:
            rects = [(*sorted(rnd.sample(range(-10, 11), 2)), *sorted(rnd.sample(range(-10, 11), 2)), i)
                     for i in range(size)]
            expected = any(max(a, e) < min(b, f) and max(c, g) < min(d, h)
                           for a, b, c, d, i in rects for e, f, g, h, j in rects if i < j)
            self.assertEqual(bool(list(slab.overlaps(rects))), expected, rects)
        touching = [(0, 2, 0, 3, 1), (2, 4, 0, 3, 2), (0, 4, 3, 4, 3), (4, 5, 4, 5, 4)]
        self.assertEqual(list(slab.overlaps(touching)), [])

    def test_cli_no_overwrite(self):
        """Сборка плиты с другим шагом не меняет ни один файл исходной сетки."""
        def run(*args, expected):
            cli = [sys.executable, "-B", "-X", "utf8", ROOT / "scripts/slab.py", *args]
            proc = subprocess.run(cli, capture_output=True)
            self.assertEqual(proc.returncode, expected, proc.stderr)
            return json.loads(proc.stdout)

        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder) / "build"
            self.assertEqual(run("build", ROOT / "references/slab.json", out, expected=0)["status"], "ok")
            saved = {name: (out/name).read_bytes() for name in ("model.json", "groups.json", "audit.json")}
            other = Path(folder) / "coarse.json"
            other.write_text(json.dumps(dict(plan(), x=[0, 5])), encoding="utf-8")
            error = run("build", other, out, expected=1)
            self.assertEqual(error["status"], "error")
            self.assertIn("Каталог уже существует", error["message"])
            self.assertEqual({name: (out/name).read_bytes() for name in saved}, saved)
            self.assertEqual(run("audit", out/"model.json", expected=0)["elementCount"], 80)


if __name__ == "__main__":
    unittest.main()
