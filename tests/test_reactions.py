"""Автономная проверка опорных реакций, равновесия и местных осей."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import reactions as r

# Вручную заданные усилия в кН и кН·м укладываются в 10 значащих цифр отчёта.
# 1e-12 покрывает погрешность float в кН, кН·м и компонентах повёрнутых осей.
# Относительная добавка на этих масштабах не нужна.
EPS = 1e-12
KN_PER_TF = 9.80665

# Консоль вдоль +X длиной 2 м. Заделка в узле 1, свободный конец в узле 2.
CANTILEVER = dict(nodes=[[1, 0, 0, 0], [2, 2, 0, 0]], elements=[[1, 10, "1, 2"]],
                  restraints=[[1, "1", "", "1", "", "1", "", ""]],
                  cases=[[1, "Груз"]], units=dict(geometry=0, force=4, forceLength=0),
                  systemLabel=2, table17=[[1, 0]], table22=[[1, 2]])
# На конце FZ = −1 тс. На заделку действуют FX = −2 тс, MY = −3 тс·м.
INPUT = """( 0/ 1; Example/ 2; 2/ 33;M 1 CM 100 T 1 C 1 / )
( 1/ 10 1 1 2/ )
( 4/ 0 0 0 / 2 0 0 / )
( 5/ 1 1 3 5 / )
( 6/ 2 0 3 1 1 / 1 0 1 2 1 / 1 0 5 3 1 / )
( 7/ 1 1 0 / 2 2 0 / 3 3 0 / )"""
HEADER = "Id;Code;ЗАГР;КоЭ/Тип КЭ;СУПЭЛЕМ;ЭЛЕМ;СЕЧ;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW;\n"
START = "2;1;1;10;0;1;1;0;0;-19.6133;9.80665;0;0;0;0;0;0;\n"
END = "3;1;1;10;0;1;2;0;0;0;9.80665;0;0;0;0;0;0;\n"
COMBINED = ("1;1; 1 (A1);10;0;1;1;0;0;9.80665;-4.903325;0;0;0;0;0;0;\n"
            "2;1; 1 (A1);10;0;1;2;0;0;0;-4.903325;0;0;0;0;0;0;\n")


def write_cantilever(folder, *, forces=START+END, source=INPUT, support_fx=2, factor=-0.5, **model):
    """Записать пример консоли с явно заданными отличиями от исходной выгрузки."""
    readback = dict(units="tf", length="m", names={"1": "Груз"},
                    loads=[dict(target=i, direction=d, case=1, code=0, values=[v, 0])
                           for i, d, v in [(2, 3, 1), (1, 1, support_fx), (1, 5, 3)]],
                    rsn=[dict(name="Отрицательное", factors=[factor])])
    files = {"model.json": json.dumps(CANTILEVER | model), "readback.json": json.dumps(readback),
             "input.txt": source, "T.6_1.full.csv": HEADER + "1;1-S;Груз;\n" + forces,
             "T.58_1.full.csv": HEADER.replace("ЗАГР", "") + COMBINED}
    for name, text in files.items():
        (folder / name).write_text(text, encoding="utf-8-sig")


class CantileverTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.folder = Path(temp.name)

    def check_cantilever(self, **changes):
        write_cantilever(self.folder, **changes)
        return r.check(self.folder)

    def test_support_loads_and_negative_combination(self):
        """Силы и пара на заделке участвуют в реакции, РСН с −0,5 меняет её знак."""
        result = self.check_cantilever(support_fx=2, factor=-0.5)
        self.assertEqual(result["status"], "ok", result)
        # FX = 2 тс, FZ = 1 тс, MY = 3 − 1·2 = 1 тс·м по правилу правой руки.
        for group, factor in (("cases", 1), ("rsn", -0.5)):
            entry, = result[group]
            support, = entry["reactions"]
            self.assertEqual(support["node"], 1)
            for key, value in dict(FX=2, FY=0, FZ=1, MX=0, MY=1, MZ=0).items():
                self.assertAlmostEqual(support[key], factor * value * KN_PER_TF, delta=EPS, msg=(group, key))

    def test_cli_reports_balanced_cantilever(self):
        """Команда возвращает код успеха и JSON с проверенными исходными данными."""
        write_cantilever(self.folder)
        p = subprocess.run([sys.executable, "-B", "-X", "utf8", ROOT / "scripts/reactions.py", self.folder],
                           capture_output=True, encoding="utf-8")
        self.assertEqual(p.returncode, 0, p.stderr or p.stdout)
        report = json.loads(p.stdout)
        self.assertEqual(report["status"], "ok")
        self.assertTrue(report["input_checked"])

    def test_missing_member_or_invalid_sections(self):
        """Потерю конца стержня, всего КЭ и повтор сечения нужно различать."""
        for forces, cause in ((START, "Группа 1, КЭ 1. Пропуск сечения"),
                              ("", "В группе 1 отсутствуют элементы [1]"),
                              (START+END+END, "Повтор сечения 2 у КЭ 1")):
            with self.subTest(cause=cause):
                result = self.check_cantilever(forces=forces)
                self.assertEqual(result["status"], "failed")
                self.assertIn(cause, result["errors"][0])

    def test_last_section_missing_from_all_cases(self):
        """Двух последовательных сечений недостаточно, если таблица 22 требует три."""
        result = self.check_cantilever(table22=[[1, 3]])
        self.assertEqual(result["status"], "failed")
        self.assertEqual(result["errors"], ["Число сечений в CSV и таблице 22 не совпадает"])

    def test_reversed_start_moment(self):
        """Смена знака MY в заделке нарушает равновесие стержня и всей рамы."""
        result = self.check_cantilever(forces=START.replace("-19.6133", "19.6133") + END)
        self.assertEqual(result["status"], "failed")
        errors = result["cases"][0]["errors"]
        self.assertCountEqual([(e["where"], e["components"]) for e in errors],
                              [("КЭ 1", ["MY"]), ("Рама", ["MY"])])
        for error in errors:
            self.assertAlmostEqual(error["residual"]["MY"], 2 * 19.6133, delta=EPS)

    def test_free_node_imbalance(self):
        """Ошибка QZ на свободном конце не видна в общем балансе рамы."""
        result = self.check_cantilever(forces=START + END.replace("9.80665", "9.8"))
        case = result["cases"][0]
        self.assertEqual(case["status"], "failed")
        self.assertIn(("Свободные компоненты узла 2", ["FZ"]),
                      [(e["where"], e["components"]) for e in case["errors"]])
        self.assertAlmostEqual(case["free_max_abs"]["FZ"], 9.80665 - 9.8, delta=EPS)
        self.assertAlmostEqual(case["residual"]["FZ"], 0, delta=EPS)

    def test_mismatch_with_solver_input(self):
        """Сверка с input.txt выявляет подмену нагрузки на опоре, угла или шарнира."""
        variants = [
            (dict(support_fx=4), "Нагрузки в readback.json и input.txt различаются"),
            (dict(table17=[[1, 90]]), "Угол КЭ 1 не совпадает с input.txt"),
            (dict(table15=[[1] + [""]*11 + [0, "", ""]]), "Шарниры в model.json и input.txt различаются"),
        ]
        for change, cause in variants:
            with self.subTest(change=change):
                result = self.check_cantilever(**change)
                self.assertEqual(result["status"], "failed")
                self.assertEqual(result["errors"], [cause])

    def test_wrong_combination_sign(self):
        """Коэффициент +0,5 при усилиях для −0,5 нарушает баланс только в РСН."""
        result = self.check_cantilever(factor=0.5)
        self.assertEqual(result["cases"][0]["status"], "ok")
        combo = result["rsn"][0]
        self.assertEqual(combo["status"], "failed")
        self.assertAlmostEqual(combo["residual"]["FZ"], -KN_PER_TF, delta=EPS)
        self.assertAlmostEqual(combo["residual"]["MY"], 2 * KN_PER_TF, delta=EPS)

    def test_hinge_moment_at_selected_end(self):
        """На свободном конце MY нулевой, а у заделки шарнир противоречит усилиям."""
        for end, column, status, moments in ((2, 12, "ok", (0, 0)), (1, 5, "failed", (-19.6133, 9.80665))):
            with self.subTest(end=end):
                row = [1] + [""] * 14
                row[column] = 0
                result = self.check_cantilever(table15=[row], source=INPUT + f"\n( 2/ 1 {end} 5 0/ )\n")
                self.assertEqual(result["status"], status, result)
                self.assertEqual(result["counts"]["hinge_checks"], 2)
                self.assertEqual(result["counts"]["hinge_mismatches"], 0 if end == 2 else 2)
                self.assertAlmostEqual(result["max_abs_hinge_moment"], abs(moments[0]), delta=EPS)
                for group, expected in zip(("cases", "rsn"), moments):
                    entry = result[group][0]
                    hinge, = entry["hinges"]
                    self.assertEqual((hinge["section"], hinge["component"]), (end, "MY"))
                    self.assertAlmostEqual(hinge["moment"], expected, delta=EPS)
                    self.assertEqual([e["where"] for e in entry["errors"]], [] if end == 2 else ["Шарнир"])

    def test_unsupported_model_requires_review(self):
        """Податливый шарнир, жёсткая вставка и единицы сил вне кН требуют ручной проверки."""
        variants = [
            (dict(table15=[[1] + [""]*4 + [0.01] + [""]*9]), "Допускаются только нулевые вращательные шарниры"),
            (dict(table14=[[1, 1, 0, 0, 0, 0, 0, "-"]]), "table14 КЭ 1. Допускаются только элементы без вставок"),
            (dict(units=dict(geometry=0, force=2, forceLength=0)), "Требуются геометрия в м, усилия в кН и кН·м"),
        ]
        for change, cause in variants:
            with self.subTest(change=change):
                result = self.check_cantilever(**change)
                self.assertEqual(result["status"], "review")
                self.assertIn(cause, result["warnings"][0])


class LocalAxesTests(unittest.TestCase):
    def assert_vector(self, actual, expected):
        for got, want in zip(actual, expected, strict=True):
            self.assertAlmostEqual(got, want, delta=EPS)

    def test_vertical_and_horizontal_directions(self):
        """При развороте вертикали y₁ остаётся вдоль −Y, для стержней вдоль ±Y меняет знак."""
        for sign in (-1, 1):
            _, (_, y, z) = r.axes((0, 0, 0), (0, 0, 3*sign))
            self.assertEqual(y, (0, -1, 0))
            self.assertEqual(z, (sign, 0, 0))
            _, (_, y, z) = r.axes((0, 0, 0), (0, 3*sign, 0))
            self.assertEqual(y, (-sign, 0, 0))
            self.assertEqual(z, (0, 0, 1))

    def test_right_hand_rotation(self):
        """Поворот вокруг x₁ на 90° и 30° переводит ось y₁ в сторону z₁."""
        _, (_, y, z) = r.axes((0, 0, 0), (0, 3, 0), 90)
        self.assert_vector(y, (0, 0, 1))
        self.assert_vector(z, (1, 0, 0))
        _, (_, y, z) = r.axes((0, 0, 0), (0, 0, 3), 30)
        self.assert_vector(y, (0.5, -(3**0.5)/2, 0))
        self.assert_vector(z, ((3**0.5)/2, 0.5, 0))

    def test_inclined_local_point_force(self):
        """На наклонном КЭ сила вдоль −z₁ даёт FX, FZ и MY, направление y₁ требует сверки."""
        nodes = {1: (0, 0, 0), 2: (4, 0, 3)}
        bars = {1: (1, 2, *r.axes(nodes[1], nodes[2]))}
        data = dict(units="tf", length="m", loads=[
            dict(code=5, direction=3, case=1, target=1, values=[1, 1, 0, 0])])
        report = dict(warnings=[], local_loads=0)
        load, = r.loads_by_case(data, [1], nodes, bars, report)[1]
        # Треугольник 3–4–5. Сила 1 тс перпендикулярна плечу 1 м.
        self.assert_vector(load[3], (0.6*KN_PER_TF, 0, -0.8*KN_PER_TF, 0, KN_PER_TF, 0))
        self.assertEqual(report["warnings"], [])
        data["loads"][0]["direction"] = 2
        r.loads_by_case(data, [1], nodes, bars, report)
        self.assertEqual(report["warnings"], ["КЭ 1. Этот тип местной нагрузки не проверен на выгрузке ЛИРЫ."])

    def test_opposite_triangular_loads_form_a_couple(self):
        """Линейная нагрузка от +3 до −3 тс/м на 2 м даёт нулевую силу и пару −2 тс·м."""
        readback = dict(units="tf", length="m", loads=[
            dict(code=17, direction=3, case=1, target=1, values=[3, 0, -3, 2])])
        nodes, bars, _ = r.geometry(CANTILEVER)
        pieces = r.loads_by_case(readback, [1], nodes, bars, {})[1]
        # Интеграл x·(3 − 3x) по [0, 2] даёт MY = −2 тс·м.
        total = tuple(map(sum, zip(*(p[3] for p in pieces))))
        self.assert_vector(total, (0, 0, 0, 0, -2*KN_PER_TF, 0))


if __name__ == "__main__":
    unittest.main()
