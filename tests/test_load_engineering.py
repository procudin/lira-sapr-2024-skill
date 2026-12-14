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


def expand_kn(geometry, *loads):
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
        """На наклонном стержне длиной 5 м сила в конце, момент и интенсивности сохраняют знаки и оси."""
        # L = √(3² + 4²) = 5 м. Здесь и для плиты деление на 9,80665 кН/тс
        # даёт точные кратные 0,5 в тс, тс·м и тс/м или тс/м². Допуск не нужен.
        rows = expand_kn(BAR, load("node", -19.6133, "MY", [1, 2]),
                         load("uniform", 4.903325, system="local"),
                         load("point", -9.80665, at=5),
                         load("trapezoid", 0, at=.5, end=4, endValue=-19.6133, system="local"))
        self.assertEqual(rows, [[1, 0, 5, 1, [-2, 0]], [2, 0, 5, 1, [-2, 0]],
                                [7, 6, 3, 1, [.5, 0, 0, 0]], [7, 15, 3, 1, [-1, 5, 0, 0]],
                                [7, 7, 3, 1, [0, .5, -2, 4]]])

    def test_plate_pressure_and_point_use_different_dimensions(self):
        """На плите 3×2 м давление по Z передаётся в тс/м², сила в тс, привязки в метрах."""
        rows = expand_kn(PLATE, load("pressure", 19.6133), load("platePoint", -4.903325, x=2.5, y=1))
        self.assertEqual(rows, [[7, 16, 3, 1, [2, 0, 0, 0]], [7, 15, 3, 1, [-.5, 2.5, 1, 0]]])

    def test_invalid_bar_targets_or_offsets(self):
        """Для рамы XZ отклоняются недоступные цели, оси и привязки вне стержня длиной 5 м."""
        for item, reason in (
            (load("node", 1, targets=[3]), "Нет узла 3"),
            (load("uniform", 1, targets=[7, 7]), "targets требует уникальных номеров"),
            (load("pressure", 1), "элемент плиты КЭ 11 с номером 7"),
            (load("node", 1, "Y", [1]), "Направление Y вне плоскости XZ"),
            (load("point", 1, at=-.01), "at вне диапазона"),
            (load("point", 1, at=5.01), "Привязка вне длины стержня 7"),
            (load("trapezoid", 1, at=1, end=1, endValue=0), "Вторая привязка трапеции должна быть больше"),
            (load("trapezoid", 1, at=2, end=5.01, endValue=1), "Привязка вне длины стержня 7"),
            (load("trapezoid", 1, "X", system="local", at=0, end=5, endValue=0), "Недоступное направление трапеции"),
        ):
            with self.subTest(item=item), self.assertRaisesRegex(ValueError, reason):
                expand_kn(BAR, item)

    def test_plate_point_strictly_inside(self):
        """Относительно угла (5, 6) м допустимы только 0 < x < 3 и 0 < y < 2 м."""
        for x, y in ((0, 1), (3, 1), (1, 0), (1, 2), (6, 7)):
            with self.subTest(x=x, y=y), self.assertRaisesRegex(ValueError, "Точка должна быть внутри КЭ 7"):
                expand_kn(PLATE, load("platePoint", 1, x=x, y=y))

    def test_rsn_requires_one_factor_per_case_and_respects_exclusion(self):
        """Для двух взаимоисключающих загружений нужен ровно один ненулевой коэффициент РСН."""
        plan = combination_plan()
        for setting in plan["rsu"]:
            setting["group"] = 2
        for factors, reason in (([1], "R требует 2 значений"), ([0, 0], "Сочетание из нулей"),
                                ([1, -.5], "содержит взаимоисключающие загружения")):
            plan["rsn"][0]["factors"] = factors
            with self.subTest(factors=factors), self.assertRaisesRegex(ValueError, reason):
                loadplan.validate(plan)
        plan["rsn"][0]["factors"] = [0, -.5]
        rows, settings = loadplan.validate(plan)
        self.assertEqual(rows[1], [2, 0, 3, 2, [-2, 0]])
        self.assertEqual(settings[1], [2, 0, 1, 2, 0, 0, 0, 1.2, 0, 1, .9, .25, .6, 0])

    def test_rsu_signed_ranges(self):
        """Знак диапазона РСУ относится ко всем номерам, повторы и выход за пределы запрещены."""
        self.assertEqual(check_rsn.included_cases("1 -2...-4", range(1, 5)), [1, -2, -3, -4])
        for ids, reason in (("1 -1", "номера загружений РСУ"), ("", "номера загружений РСУ"),
                            ("3...2", "Недопустимый диапазон"), ("1...5", "Недопустимый диапазон")):
            with self.subTest(ids=ids), self.assertRaisesRegex(ValueError, reason):
                check_rsn.included_cases(ids, range(1, 5))


class Combinations(unittest.TestCase):
    """Консоль вдоль X, заделка в узле 1. В узле 2 по Z заданы G = 4 тс и Q = −2 тс."""

    def cantilever(self):
        """Записать ручной эталон для двух узлов и двух концевых сечений."""
        tmp = TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.folder = Path(tmp.name)
        self.write("input.txt", """(0/ 2; 2/ 8; 1/ 33; M 1 CM 100 T 1 C 1/ 39; 1: G ; 2: Q ; /)
(1/ 10 1 1 2 /)
(3/ 1 1 /)
(4/ 0 0 0 / 2 0 0 /)
(5/ 1 1 3 5 /)
(6/ 2 0 3 1 1 / 2 0 3 2 2 /)
(7/ 1 4 0 / 2 -2 0 /)
(8/ 0 0 0 0 0 0 0 1.1 1 1 1 1 1 1 / 2 0 1 0 0 0 0 1.2 0 1 .9 .25 .6 0 /)""")
        self.write("t.39_1.csv", "1;;N загр;;1\n2;;1;(P);1.5\n3;;2;(Pt);-0.5")
        self.write("t.48_1.csv", "1;;1;G;Постоянная;;+;0;;1.1;1;1;1;1;1;1\n"
                                 "2;;2;Q;Кратковременная;;±;0;;1.2;0;1;.9;.25;.6;0")
        nodes = "ID;CODE;ЗАГР;СУПЭЛЕМ;УЗЕЛ;X;Y;Z;UX;UY;UZ;W\n"
        forces = "ID;CODE;ЗАГР;СУПЭЛЕМ;ЭЛЕМ;КОЭ/ТИП КЭ;СЕЧ;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW\n"
        # Заданы пары (Z, UY) в мм и мрад. 1,5·(−0,8; 0,6) − 0,5·(0,4; −0,3) = (−1,4; 1,05).
        self.write("t.5_1.full.csv", nodes +
                   "1;;1;0;1;0;0;0;0;0;0;0\n2;;2;0;1;0;0;0;0;0;0;0\n"
                   "3;;2;0;2;0;0;.4;0;-.3;0;0\n4;;1;0;2;0;0;-.8;0;.6;0;0")
        self.write("t.23_1.full.csv", nodes.replace("ЗАГР", "РСН") +
                   "1;;1 R;0;1;0;0;0;0;0;0;0\n2;;1 R;0;2;0;0;-1.4;0;1.05;0;0")
        # Сила P даёт QZ = P, MY у заделки = −P·2 м, на свободном конце MY = 0.
        # РСН даёт 1,5·4 − 0,5·(−2) = 7 тс. РСУ по СТ 3 даёт 4 − 0,25·(−2) = 4,5 тс.
        self.write("t.6_1.full.csv", forces +
                   "1;;1;0;1;1/10;1;0;0;-8;4;0;0;0;0;0;0\n2;;2;0;1;1/10;1;0;0;4;-2;0;0;0;0;0;0\n"
                   "3;;1;0;1;1/10;2;0;0;0;4;0;0;0;0;0;0\n4;;2;0;1;1/10;2;0;0;0;-2;0;0;0;0;0;0")
        self.write("t.58_1.full.csv", forces.replace("ЗАГР", "") +
                   "1;;1 R;0;1;1/10;1;0;0;-14;7;0;0;0;0;0;0\n2;;1 R;0;1;1/10;2;0;0;0;7;0;0;0;0;0;0")
        self.write("t.8_1.full.csv", "ID;CODE;ЗАГРУЖЕНИЯ;СТ;КРТ;Г;СУПЭЛЕМ;ЭЛЕМ;НС;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW\n"
                   "1;;1 -2;3;1;A;0;1;1;0;0;-9;4.5;0;0;0;0;0;0\n2;;1 -2;3;1;A;0;1;2;0;0;0;4.5;0;0;0;0;0;0")
        return combination_plan()

    def write(self, name, data):
        (self.folder / name).write_text(data, encoding="utf-8-sig")

    def change(self, name, before, after):
        data = (self.folder / name).read_text(encoding="utf-8-sig")
        self.assertIn(before, data)
        self.write(name, data.replace(before, after, 1))

    def verify(self, plan, *, with_model=True, displacements=2):
        if with_model:
            model = dict(systemLabel=2, nodes=[[1, 0, 0, 0], [2, 2, 0, 0]],
                         elements=[[1, 10, "1,2"]], units=dict(displacements=displacements))
            self.write("model.json", json.dumps(model))
        report = dict(counts={}, max_abs={}, errors=[])
        check_rsn.verify(plan, self.folder, report)
        return report

    def test_manual_superposition_in_all_sections(self):
        """Для РСН 1,5G − 0,5Q и РСУ G − 0,25Q проверяются все компоненты обоих сечений."""
        report = self.verify(self.cantilever())
        self.assertEqual(report["errors"], [])
        counts = report["counts"]
        self.assertEqual(counts["nodes_compared"], 2 * 7)
        self.assertEqual(counts["sections_compared"], 2 * 10)
        self.assertEqual(counts["rsu_comparisons"], 2 * 10)
        self.assertEqual(counts["zero_limited"], 0)

    def test_wrong_sign_of_moment_and_wrong_rsu_shear(self):
        """В заделке выявляются оба искажения, +14 вместо −14 тс·м в РСН и 4,6 вместо 4,5 тс в РСУ."""
        plan = self.cantilever()
        self.change("t.58_1.full.csv", ";-14;", ";14;")
        self.change("t.8_1.full.csv", ";4.5;", ";4.6;")
        report = self.verify(plan)
        self.assertEqual(report["counts"]["mismatches"], 1)
        self.assertEqual(report["counts"]["rsu_mismatches"], 1)
        self.assertCountEqual([(e["point"], e["component"], e["expected"], e["actual"]) for e in report["errors"]],
                              [((0, 1, 1), "MY", -14, 14), ((0, 1, 1), "QZ", 4.5, 4.6)])

    def test_missing_rsn_displacements_at_tip(self):
        """Отсутствие строки узла 2 в таблице 23 отмечается как пропуск РСН 1."""
        plan = self.cantilever()
        self.change("t.23_1.full.csv", "2;;1 R;0;2;0;0;-1.4;0;1.05;0;0", "")
        self.assertEqual(self.verify(plan)["errors"], [dict(point=(0, 2), missing_cases=[], missing_rsn=[1])])

    def test_matrix_sign_must_match_plan(self):
        """В таблице 39 у Q недопустима замена коэффициента −0,5 на +0,5."""
        plan = self.cantilever()
        self.change("t.39_1.csv", ";-0.5", ";0.5")
        with self.assertRaisesRegex(ValueError, "Изменился коэффициент РСН 1 для загружения 2"):
            self.verify(plan)

    def test_rsu_sign_change_needs_permission(self):
        """В РСУ разрешена смена знака Q, но запрещена смена знака G."""
        plan = self.cantilever()
        self.change("t.8_1.full.csv", ";1 -2;", ";-1 -2;")
        with self.assertRaisesRegex(ValueError, "Для загружения 1 не задана перемена знака"):
            self.verify(plan)

    def test_zero_displacement_tolerance_only_in_mm(self):
        """Нуль таблицы 23 при ожидаемых 1,5 × 0,00012 = 0,00018 допустим только в мм."""
        plan = self.cantilever()
        self.change("t.5_1.full.csv", ";0;0;-.8;", ";.00012;0;-.8;")
        report = self.verify(plan, displacements=2)
        self.assertEqual(report["errors"], [])
        self.assertEqual(report["counts"]["zero_limited"], 1)
        report = self.verify(plan, displacements=0)
        self.assertEqual(report["counts"]["mismatches"], 1)
        self.assertEqual(report["errors"][0]["component"], "X")

    def test_input_nodes_still_required_without_snapshot(self):
        """Без model.json узел 2 из документа 4 обязателен, даже если его нет и в 5, и в 23."""
        plan = self.cantilever()
        for name in ("t.5_1.full.csv", "t.23_1.full.csv"):
            lines = (self.folder / name).read_text(encoding="utf-8-sig").splitlines()
            self.write(name, "\n".join(line for line in lines if line.split(";")[4] != "2"))
        with self.assertRaisesRegex(ValueError, r"Неполный набор узлов.*\(0, 2\)"):
            self.verify(plan, with_model=False)

    def test_unknown_sign_in_table_48(self):
        """Неизвестный символ таблицы 48 не разрешает смену знака загружения Q."""
        plan = self.cantilever()
        self.change("t.48_1.csv", ";±;", ";???;")
        with self.assertRaisesRegex(ValueError, "РСУ в таблице 48 для загружения 2"):
            self.verify(plan)

    def test_input_rsu_factor_must_match_plan(self):
        """Замена 0,25 на 0,99 в документе 8 выявляется даже при верной таблице 48."""
        plan = self.cantilever()
        self.change("input.txt", "1.2 0 1 .9 .25", "1.2 0 1 .9 .99")
        with self.assertRaisesRegex(ValueError, "параметры РСУ в документе 8 для загружения 2"):
            self.verify(plan)

    def test_consistent_but_nonexistent_node_in_plan_and_input(self):
        """Совпадение плана и документа 6 не разрешает приложить силу к отсутствующему узлу 3."""
        plan = self.cantilever()
        plan["cases"][1]["loads"][0]["targets"] = [3]
        self.change("input.txt", "2 0 3 2 2 /", "3 0 3 2 2 /")
        with self.assertRaisesRegex(ValueError, "Нет узла 3"):
            self.verify(plan)


if __name__ == "__main__":
    unittest.main()
