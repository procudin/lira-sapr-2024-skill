"""Автономные эталоны для плана нагрузок и линейных сочетаний ЛИРА-САПР."""
import json
import sys
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'scripts'))
import check_rsn
import loadplan


BAR = ({1: (0, 0, 0), 2: (3, 0, 4)}, {7: (10, 1, 2)}, 2)
PLATE = ({1: (5, 6, 0), 2: (8, 6, 0), 3: (5, 8, 0), 4: (8, 8, 0)},
         {7: (11, 1, 2, 3, 4)}, 3)


def load(kind, value, axis="Z", targets=(7,), **data):
    return dict(kind=kind, targets=list(targets), axis=axis, value=value, **data)


def expand(geometry, *loads):
    case = dict(id=1, name="Тест", loads=list(loads))
    return loadplan.validate(dict(mode="replace", units="kN", cases=[case]), geometry)[0]


def combination_plan():
    return dict(
        mode="replace", units="tf",
        cases=[dict(id=1, name="G", loads=[load("node", 4, targets=[2])]),
               dict(id=2, name="Q", loads=[load("node", -2, targets=[2])])],
        rsu=[dict(case=1, kind="P", gamma=1.1, long=1, factors=[1] * 5),
             dict(case=2, kind="Pt", gamma=1.2, long=0, sign=1, factors=[1, .9, .25, .6, 0])],
        rsn=[dict(name="R", factors=[1.5, -.5])])


class Loads(unittest.TestCase):
    def test_bar_force_moment_and_intensity_in_tf(self):
        # 1 тс = 9,80665 кН. Привязки вдоль наклонного стержня остаются в м.
        rows = expand(BAR, load("node", -19.6133, "MY", [1, 2]),
                      load("uniform", 4.903325, system="local"),
                      load("point", -9.80665, at=5),
                      load("trapezoid", 0, at=.5, end=4, endValue=-19.6133, system="local"))
        self.assertEqual(rows, [[1, 0, 5, 1, [-2, 0]], [2, 0, 5, 1, [-2, 0]],
                                [7, 6, 3, 1, [.5, 0, 0, 0]], [7, 15, 3, 1, [-1, 5, 0, 0]],
                                [7, 7, 3, 1, [0, .5, -2, 4]]])

    def test_plate_pressure_and_point_use_different_dimensions(self):
        # Давление на 6 м² передаётся в тс/м². Обе координаты точки отсчитываются от узла 1.
        rows = expand(PLATE, load("pressure", 19.6133), load("platePoint", -4.903325, x=2.5, y=1))
        self.assertEqual(rows, [[7, 16, 3, 1, [2, 0, 0, 0]], [7, 15, 3, 1, [-.5, 2.5, 1, 0]]])

    def test_invalid_bar_targets_or_offsets(self):
        for item in (load("node", 1, targets=[3]), load("uniform", 1, targets=[7, 7]),
                     load("pressure", 1), load("node", 1, "Y", [1]),
                     load("point", 1, at=-.01), load("point", 1, at=5.01),
                     load("trapezoid", 1, at=1, end=1, endValue=0),
                     load("trapezoid", 1, at=2, end=5.01, endValue=1),
                     load("trapezoid", 1, "X", system="local", at=0, end=5, endValue=0)):
            with self.subTest(item=item), self.assertRaises(ValueError):
                expand(BAR, item)

    def test_plate_point_strictly_inside(self):
        for x, y in ((0, 1), (3, 1), (1, 0), (1, 2), (6, 7)):
            with self.subTest(x=x, y=y), self.assertRaises(ValueError):
                expand(PLATE, load("platePoint", 1, x=x, y=y))

    def test_rsn_requires_one_factor_per_case_and_respects_exclusion(self):
        plan = combination_plan()
        for setting in plan["rsu"]:
            setting["group"] = 2
        for factors in ([1], [0, 0], [1, -.5]):
            plan["rsn"][0]["factors"] = factors
            with self.subTest(factors=factors), self.assertRaises(ValueError):
                loadplan.validate(plan)
        plan["rsn"][0]["factors"] = [0, -.5]
        rows, settings = loadplan.validate(plan)
        self.assertEqual(rows[1], [2, 0, 3, 2, [-2, 0]])
        self.assertEqual(settings[1], [2, 0, 1, 2, 0, 0, 0, 1.2, 0, 1, .9, .25, .6, 0])

    def test_rsu_signed_ranges(self):
        self.assertEqual(check_rsn.included_cases("1 -2...-4", range(1, 5)), [1, -2, -3, -4])
        for ids in ("1 -1", "3...2", "1...5", ""):
            with self.subTest(ids=ids), self.assertRaises(ValueError):
                check_rsn.included_cases(ids, range(1, 5))


class Combinations(unittest.TestCase):
    """Два базовых вектора. РСН = 1,5 G − 0,5 Q. РСУ по СТ 3 = G − 0,25 Q."""

    def setUp(self):
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.folder = Path(tmp.name)
        self.plan = combination_plan()
        self.model = dict(systemLabel=2, nodes=[[1, 0, 0, 0], [2, 2, 0, 0]],
                          elements=[[1, 10, "1,2"]], units=dict(displacements=2))
        self.write("input.txt", """(0/ 2; 2/ 8; 1/ 33; M 1 CM 100 T 1 C 1/ 39; 1: G ; 2: Q ; /)
(1/ 10 1 1 2 /)
(3/ 1 1 /)
(4/ 0 0 0 / 2 0 0 /)
(6/ 2 0 3 1 1 / 2 0 3 2 2 /)
(7/ 1 4 0 / 2 -2 0 /)
(8/ 0 0 0 0 0 0 0 1.1 1 1 1 1 1 1 / 2 0 1 0 0 0 0 1.2 0 1 .9 .25 .6 0 /)""")
        self.write("t.39_1.csv", "1;;N загр;;1\n2;;1;(P);1.5\n3;;2;(Pt);-0.5")
        self.write("t.48_1.csv", "1;;1;G;Постоянная;;+;0;;1.1;1;1;1;1;1;1\n"
                                 "2;;2;Q;Кратковременная;;±;0;;1.2;0;1;.9;.25;.6;0")
        nodes = "ID;CODE;ЗАГР;СУПЭЛЕМ;УЗЕЛ;X;Y;Z;UX;UY;UZ;W\n"
        forces = "ID;CODE;ЗАГР;СУПЭЛЕМ;ЭЛЕМ;КОЭ/ТИП КЭ;СЕЧ;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW\n"
        self.write("t.5_1.full.csv", nodes +
                   "1;;1;0;1;0;0;0;0;0;0;0\n2;;2;0;1;0;0;0;0;0;0;0\n"
                   "3;;2;0;2;0;0;.4;0;-.3;0;0\n4;;1;0;2;0;0;-.8;0;.6;0;0")
        self.write("t.23_1.full.csv", nodes.replace("ЗАГР", "РСН") +
                   "1;;1 R;0;1;0;0;0;0;0;0;0\n2;;1 R;0;2;0;0;-1.4;0;1.05;0;0")
        self.write("t.6_1.full.csv", forces +
                   "1;;1;0;1;1/10;1;0;0;-8;4;0;0;0;0;0;0\n2;;2;0;1;1/10;1;0;0;4;-2;0;0;0;0;0;0\n"
                   "3;;1;0;1;1/10;2;0;0;0;4;0;0;0;0;0;0\n4;;2;0;1;1/10;2;0;0;0;-2;0;0;0;0;0;0")
        self.write("t.58_1.full.csv", forces.replace("ЗАГР", "") +
                   "1;;1 R;0;1;1/10;1;0;0;-14;7;0;0;0;0;0;0\n2;;1 R;0;1;1/10;2;0;0;0;7;0;0;0;0;0;0")
        self.write("t.8_1.full.csv", "ID;CODE;ЗАГРУЖЕНИЯ;СТ;КРТ;Г;СУПЭЛЕМ;ЭЛЕМ;НС;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW\n"
                   "1;;1 -2;3;1;A;0;1;1;0;0;-9;4.5;0;0;0;0;0;0\n2;;1 -2;3;1;A;0;1;2;0;0;0;4.5;0;0;0;0;0;0")

    def write(self, name, data):
        (self.folder / name).write_text(data, encoding="utf-8-sig")

    def change(self, name, before, after):
        data = (self.folder / name).read_text(encoding="utf-8-sig")
        self.assertIn(before, data)
        self.write(name, data.replace(before, after, 1))

    def verify(self, with_model=True):
        if with_model:
            self.write("model.json", json.dumps(self.model))
        report = dict(counts={}, max_abs={}, errors=[])
        check_rsn.verify(self.plan, self.folder, report)
        return report

    def test_manual_superposition_in_all_sections(self):
        report = self.verify()
        self.assertEqual(report["errors"], [])
        counts = report["counts"]
        self.assertEqual(counts["nodes_compared"], 2 * 7)
        self.assertEqual(counts["sections_compared"], 2 * 10)
        self.assertEqual(counts["rsu_comparisons"], 2 * 10)
        self.assertEqual(counts["zero_limited"], 0)

    def test_wrong_sign_of_moment_and_wrong_rsu_shear(self):
        self.change("t.58_1.full.csv", ";-14;", ";14;")
        self.change("t.8_1.full.csv", ";4.5;", ";4.6;")
        report = self.verify()
        self.assertEqual(report["counts"]["mismatches"], 1)
        self.assertEqual(report["counts"]["rsu_mismatches"], 1)
        self.assertCountEqual([(e["component"], e["expected"], e["actual"]) for e in report["errors"]],
                              [("MY", -14, 14), ("QZ", 4.5, 4.6)])

    def test_missing_result_row_is_an_error(self):
        self.change("t.23_1.full.csv", "2;;1 R;0;2;0;0;-1.4;0;1.05;0;0", "")
        self.assertEqual(self.verify()["errors"], [dict(point=(0, 2), missing_cases=[], missing_rsn=[1])])

    def test_matrix_sign_must_match_plan(self):
        self.change("t.39_1.csv", ";-0.5", ";0.5")
        with self.assertRaisesRegex(ValueError, "РСН"):
            self.verify()

    def test_rsu_sign_change_needs_permission(self):
        self.change("t.8_1.full.csv", ";1 -2;", ";-1 -2;")
        with self.assertRaisesRegex(ValueError, "знака"):
            self.verify()

    def test_zero_displacement_tolerance_only_in_mm(self):
        # 1,5 × 0,00012 = 0,00018. В таблице 23 в мм возможно отсечение до нуля.
        self.change("t.5_1.full.csv", ";0;0;-.8;", ";.00012;0;-.8;")
        report = self.verify()
        self.assertEqual(report["errors"], [])
        self.assertEqual(report["counts"]["zero_limited"], 1)
        self.model["units"]["displacements"] = 0
        report = self.verify()
        self.assertEqual(report["counts"]["mismatches"], 1)
        self.assertEqual(report["errors"][0]["component"], "X")

    def test_input_nodes_still_required_without_snapshot(self):
        # Из обеих таблиц пропал один и тот же узел, но он есть в документе 4.
        for name in ("t.5_1.full.csv", "t.23_1.full.csv"):
            lines = (self.folder / name).read_text(encoding="utf-8-sig").splitlines()
            self.write(name, "\n".join(line for line in lines if line.split(";")[4] != "2"))
        with self.assertRaises(ValueError):
            self.verify(with_model=False)

    def test_unknown_sign_in_table_48(self):
        self.change("t.48_1.csv", ";±;", ";???;")
        with self.assertRaises(ValueError):
            self.verify()

    def test_input_rsu_factor_must_match_plan(self):
        self.change("input.txt", "1.2 0 1 .9 .25", "1.2 0 1 .9 .99")
        with self.assertRaises(ValueError):
            self.verify()

    def test_consistent_but_nonexistent_node_in_plan_and_input(self):
        self.plan["cases"][1]["loads"][0]["targets"] = [3]
        self.change("input.txt", "2 0 3 2 2 /", "3 0 3 2 2 /")
        with self.assertRaises(ValueError):
            self.verify()


if __name__ == "__main__":
    unittest.main()
