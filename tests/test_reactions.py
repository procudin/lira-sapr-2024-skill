"""Офлайн-тесты без ЛИРЫ и расширений Python. Запуск python -B test_reactions.py."""
from pathlib import Path
import json
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import reactions as r

HEADER = "Id;Code;ЗАГР;КоЭ/Тип КЭ;СУПЭЛЕМ;ЭЛЕМ;СЕЧ;N;MX;MY;QZ;MZ;QY;RY;RZ;BW;TW;\n"


def write(folder, name, data):
    text = data if isinstance(data, str) else json.dumps(data)
    (folder/name).write_text(text, encoding="utf-8-sig")


class Tests(unittest.TestCase):
    def setUp(self):
        # Все артефакты только в собственной временной подпапке.
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        d = self.d = Path(temp.name)
        self.model = dict(nodes=[[1, 0, 0, 0], [2, 2, 0, 0]], elements=[[1, 10, "1, 2"]],
                          restraints=[[1, "1", "", "1", "", "1", "", ""]],
                          cases=[[1, "Груз"]], units=dict(geometry=0, force=4, forceLength=0),
                          systemLabel=2, table17=[[1, 0.]], table22=[[1, 2]])
        self.loads = dict(units="tf", length="m", names={"1":"Груз"},
                          loads=[dict(target=i, direction=d, case=1, code=0, values=[v, 0])
                                 for i, d, v in [(2, 3, 1), (1, 1, 2), (1, 5, 3)]],
                          rsn=[dict(name="Отрицательное", factors=[-0.5])])
        # Консоль по X. На конце Pz = -1 тс. На заделку Fx = -2 тс, My = -3 тс·м.
        write(d, "model.json", self.model)
        write(d, "readback.json", self.loads)
        write(d, "input.txt", """( 0/ 1; Example/ 2; 2/ 33;M 1 CM 100 T 1 C 1 / )
( 1/ 10 1 1 2/ )
( 4/ 0 0 0 / 2 0 0 / )
( 5/ 1 1 3 5 / )
( 6/ 2 0 3 1 1 / 1 0 1 2 1 / 1 0 5 3 1 / )
( 7/ 1 1 0 / 2 2 0 / 3 3 0 / )""")
        self.raw = HEADER + ("1;1-S;Груз;\n2;1;1;10;0;1;1;0;0;-19.6133;9.80665;0;0;0;0;0;0;\n"
                             "3;1;1;10;0;1;2;0;0;0;9.80665;0;0;0;0;0;0;\n")
        write(d, "T.6_1.full.csv", self.raw)
        write(d, "T.58_1.full.csv", HEADER.replace("ЗАГР", "") +
              "1;1; 1 (A1);10;0;1;1;0;0;9.80665;-4.903325;0;0;0;0;0;0;\n"
              "2;1; 1 (A1);10;0;1;2;0;0;0;-4.903325;0;0;0;0;0;0;\n")

    def test_support(self):
        result = r.check(self.d)
        self.assertEqual(result["status"], "ok", result)
        first = result["cases"][0]["reactions"][0]
        self.assertAlmostEqual(first["FX"], 19.6133)
        self.assertAlmostEqual(first["FZ"], 9.80665)
        self.assertAlmostEqual(first["MY"], 9.80665)
        for k in r.KEYS:
            self.assertAlmostEqual(-first[k] / 2, result["rsn"][0]["reactions"][0][k])

    def test_cli(self):
        p = subprocess.run([sys.executable, "-B", str(ROOT / "scripts" / "reactions.py"), str(self.d)], capture_output=True)
        self.assertEqual(p.returncode, 0)
        self.assertEqual(json.loads(p.stdout.decode("ascii"))["status"], "ok")

    def test_missing_end(self):
        write(self.d, "T.6_1.full.csv", self.raw.rsplit("\n", 2)[0])
        self.assertEqual(r.check(self.d)["status"], "failed")

    def test_missing_member(self):
        write(self.d, "T.6_1.full.csv", HEADER)
        self.assertEqual(r.check(self.d)["status"], "failed")

    def test_duplicate(self):
        write(self.d, "T.6_1.full.csv", self.raw + self.raw.splitlines()[-1])
        self.assertEqual(r.check(self.d)["status"], "failed")

    def test_sign_error(self):
        write(self.d, "T.6_1.full.csv", self.raw.replace("-19.6133", "19.6133"))
        case = r.check(self.d)["cases"][0]
        self.assertEqual({e["where"] for e in case["errors"]}, {"КЭ 1", "Рама"})

    def test_free_node_imbalance(self):
        write(self.d, "T.6_1.full.csv", self.raw.replace("1;2;0;0;0;9.80665", "1;2;0;0;0;9.8"))
        case = r.check(self.d)["cases"][0]
        self.assertEqual(case["status"], "failed")
        self.assertGreater(case["free_max_abs"]["FZ"], .006)
        self.assertAlmostEqual(case["residual"]["FZ"], 0)

    def test_support_load_mismatch(self):
        self.loads["loads"][1]["values"][0] = 4
        write(self.d, "readback.json", self.loads)
        self.assertEqual(r.check(self.d)["status"], "failed")

    def test_combo_mismatch(self):
        self.loads["rsn"][0]["factors"] = [0.5]
        write(self.d, "readback.json", self.loads)
        res = r.check(self.d)
        self.assertEqual(res["cases"][0]["status"], "ok")
        self.assertEqual(res["rsn"][0]["status"], "failed")

    def test_angle_mismatch(self):
        self.model["table17"] = [[1, 90]]
        write(self.d, "model.json", self.model)
        self.assertEqual(r.check(self.d)["status"], "failed")

    def test_hinge_mismatch(self):
        self.model["table15"] = [[1] + [""] * 11 + [0.] + [""] * 2]
        write(self.d, "model.json", self.model)
        self.assertEqual(r.check(self.d)["status"], "failed")

    def test_hinge_checks(self):
        # При отпускании конца MY действительно нулевой, при отпускании начала
        # статические балансы те же, но условие на момент уже не выполняется.
        base = r.text_file(self.d/"input.txt")
        for end, column, expected, mismatches in [(2, 12, "ok", 0), (1, 5, "failed", 2)]:
            row = [1] + [""] * 14
            row[column] = 0.
            self.model["table15"] = [row]
            write(self.d, "model.json", self.model)
            write(self.d, "input.txt", base + f"\n( 2/ 1 {end} 5 0/ )\n")
            result = r.check(self.d)
            self.assertEqual(result["status"], expected, result)
            self.assertEqual(result["counts"]["hinge_checks"], 2)
            self.assertEqual(result["counts"]["hinge_mismatches"], mismatches)
            first = result["cases"][0]["hinges"][0]
            self.assertEqual((first["section"], first["component"]), (end, "MY"))
            self.assertAlmostEqual(result["max_abs_hinge_moment"], 0 if end == 2 else 19.6133)
            self.assertEqual({e["where"] for e in result["cases"][0]["errors"]},
                             set() if end == 2 else {"Шарнир"})

    def test_rotated_axes(self):
        _, (x, y, z) = r.axes((0, 0, 0), (0, 3, 0), 90)
        self.assertAlmostEqual(y[2], 1.)
        self.assertAlmostEqual(z[0], 1.)
        _, (x, y, z) = r.axes((0, 0, 0), (0, 0, 3), 30)
        self.assertAlmostEqual(y[0], .5)
        self.assertAlmostEqual(y[1], -(3**.5)/2)
        self.assertAlmostEqual(z[0], (3**.5)/2)
        self.assertAlmostEqual(z[1], .5)

    def test_inclined_force(self):
        nodes = {1:(0., 0., 0.), 2:(4., 0., 3.)}
        bars = {1:(1, 2, *r.axes(nodes[1], nodes[2]))}
        data = dict(units="tf", length="m", loads=[
            dict(code=5, direction=3, case=1, target=1, values=[1, 1, 0, 0])])
        report = dict(warnings=[], local_loads=0)
        wrench = r.loads_by_case(data, [1], nodes, bars, report)[1][0][3]
        for got, expected in zip(wrench, (.6, 0, -.8, 0, 1., 0)):
            self.assertAlmostEqual(got / r.TF, expected)
        self.assertFalse(report["warnings"])
        data["loads"][0]["direction"] = 2
        r.loads_by_case(data, [1], nodes, bars, report)
        self.assertTrue(report["warnings"])

    def test_unsupported(self):
        for key, value in (("table15", [[1] + [""] * 4 + [.01] + [""] * 9]),
                           ("table14", [[1, 1, 0, 0, 0, 0, 0, "-"]]),
                           ("units", {"geometry":0,"force":2,"forceLength":0})):
            write(self.d, "model.json", dict(self.model, **{key:value}))
            self.assertEqual(r.check(self.d)["status"], "review")

    def test_zero_resultant(self):
        # Две противоположные треугольные составляющие дают пару без суммарной силы.
        readback = dict(units="tf", length="m", loads=[
            dict(code=17, direction=3, case=1, target=1, values=[3, 0, -3, 2])])
        nodes, bars, _ = r.geometry(self.model)
        pieces = r.loads_by_case(readback, [1], nodes, bars, {})[1]
        total = r.add(*(p[3] for p in pieces))
        self.assertAlmostEqual(total[2], 0.)
        self.assertAlmostEqual(total[4], -2 * r.TF)

    def test_axes(self):
        p = (0, 0, 0)
        for sign in (-1, 1):
            _, (x, y, z) = r.axes(p, (0, 0, 3*sign))
            self.assertEqual(y, (0, -1, 0))
            self.assertEqual(z, (sign, 0, 0))
            _, (x, y, z) = r.axes(p, (0, 3*sign, 0))
            self.assertEqual(y, (-sign, 0, 0))
            self.assertEqual(z, (0, 0, 1))


if __name__ == "__main__":
    unittest.main()
