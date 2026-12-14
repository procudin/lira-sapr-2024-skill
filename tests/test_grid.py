"""Офлайн-проверка генератора, запуск python -B test_grid.py."""
import copy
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
    fixed = [1 if axis in grid.ACTIVE[label] else None for axis in grid.DOFS]
    return dict(systemLabel=label,
                nodes=[[i, *xyz] for i, xyz in enumerate(points, 1)],
                elements=[[i, 10, f"{a}, {b}"] for i, (a, b) in enumerate(connections, 1)],
                restraints=[[1, *fixed]], assignments=[[i+1, 1] for i in range(len(connections))],
                stiffnesses=example()["stiffnesses"])


def stick():
    return bars([(0, 0, 0), (3, 0, 0)], [(1, 2)])


class TestGrid(unittest.TestCase):
    def assert_code(self, obj, code):
        result = grid.audit(obj)
        self.assertEqual(result["status"], "error")
        self.assertIn(code, [e["code"] for e in result["errors"]], result)

    def test_examples(self):
        for label, totals in [(2, (18, 19, 38)), (5, (32, 40, 106))]:
            model, groups = grid.build(example(label))
            self.assertEqual(grid.audit(model)["status"], "ok")
            report = grid.audit({"tables": model, "systemLabel": label, "units": {"geometry": 0}})
            self.assertEqual(report["status"], "ok")
            self.assertEqual((report["nodeCount"], report["elementCount"], report["lengthsM"]["total"]), totals)
            self.assertEqual(sorted(groups["columns"] + groups["beamsX"] + groups["beamsY"]),
                             [e[0] for e in model["elements"]])
            for group in groups["members"]:
                for eid, a, b in zip(group["elements"], group["nodes"], group["nodes"][1:]):
                    self.assertEqual(model["elements"][eid-1], [eid, 10, f"{a}, {b}"])
                    self.assertEqual(model["assignments"][eid-1], [eid, group["section"]])
                    self.assertIn(eid, groups["levels"][group["level"]][group["kind"]])
            for d, key in enumerate(("axesX", "axesY")):
                for axis in groups[key]:
                    self.assertEqual(sorted(axis["nodes"]), [r[0] for r in model["nodes"]
                                                            if r[d+1] == axis["coordinate"]])

    def test_section_and_support_options(self):
        params = example(5)
        extra = copy.deepcopy(params["stiffnesses"][0])
        extra[0], extra[2] = 2, "#223344"
        params["stiffnesses"].append(extra)
        params["sections"].update(columns=[1, 2], beamsX=2)
        params["supports"] = dict(default="fixed", overrides=[dict(i=2, j=1, dofs="pinned"),
                                                              dict(i=1, j=2, dofs=[])])
        params["origin"] = [-11, -2.25, 3.2]
        model, groups = grid.build(params)
        self.assertEqual(model["nodes"][0], [1, -11, -2.25, 3.2])
        self.assertEqual(model["restraints"][1], [2, 1, 1, 1, None, None, None, None])
        self.assertNotIn(4, groups["supports"])
        for group in groups["members"]:
            expected = ({"columns": group["level"], "beamsX": 2, "beamsY": 1})[group["kind"]]
            self.assertEqual(group["section"], expected)
        self.assertEqual(grid.audit(model)["status"], "ok")

    def test_one_member(self):
        val = grid.audit(stick())
        self.assertEqual(val["status"], "ok")
        self.assertEqual(val["lengthsM"], dict(min=3, max=3, count=1, total=3))
        self.assertEqual(val["componentCount"], 1)

    def test_free_and_isolated(self):
        obj = bars([(0, 0, 0), (3, 0, 0), (5, 0, 0), (8, 0, 0), (10, 0, 0)],
                   [(1, 2), (3, 4)])
        self.assert_code(obj, "isolated_node")
        self.assert_code(obj, "free_component")
        self.assertEqual(grid.audit(obj)["componentCount"], 2)

    def test_rigid_motion(self):
        obj = stick()
        obj["restraints"] = [[1,1,None,1,None,None,None,None]]
        self.assert_code(obj, "rigid_motion")
        obj["restraints"].append([2,None,None,1,None,None,None,None])
        self.assertEqual(grid.audit(obj)["status"], "ok")
        obj = bars([(0,0,0), (1,0,0), (0,1,0)], [(1,2), (1,3)], 5)
        obj["restraints"] = [[i,1,1,1,None,None,None,None] for i in [1,2]]
        self.assert_code(obj, "rigid_motion")
        obj["restraints"].append([3,None,None,1,None,None,None,None])
        self.assertEqual(grid.audit(obj)["status"], "ok")

    def test_duplicate_and_zero(self):
        obj = bars([(0, 0, 0), (0, 0, 0)], [(1, 2)])
        self.assert_code(obj, "zero_length")
        self.assert_code(obj, "coincident_nodes")
        obj["nodes"][1][1] = 0.00000004
        self.assert_code(obj, "coincident_nodes")
        obj = bars([(1, 0, 0), (4, 0, 0)], [(1, 2), (2, 1)])
        self.assert_code(obj, 'duplicate_element')
        obj['nodes'].append([2, 9, 0, 0])
        self.assert_code(obj, 'duplicate_id')

    def test_invalid_assignments(self):
        for field, value, code in [
            ('assignments', [], 'missing_assignment'),
            ('assignments', [[1, 2]], 'unknown_section'),
            ('assignments', [[42, 1]], 'unknown_element'),
            ('elements', [[1, 10, '1, 99']], 'unknown_node'),
            ('elements', [[1, 44, '1, 2']], 'unsupported_type'),
            ('stiffnesses', [[1, 0, None, None, "", None, None, None, None]], 'invalid_section'),
            ('restraints', [[1, 1, 1, 1, None, None, None, None]], 'inactive_dof'),
            ('restraints', [[1, True, None, 1, None, None, None, None]], 'invalid_restraint'),
            ('restraints', [[2, 1, None, None, None, None, None, None]], 'free_component'),
            ('restraints', [[3, 1, None, 1, None, 1, None, None]], 'unknown_support')]:
            with self.subTest(field=field, value=value):
                obj = stick()
                obj[field] = value
                self.assert_code(obj, code)

    def test_intersections(self):
        self.assert_code(bars([(0, 0, 0), (4, 0, 0), (2, 0, 0), (3, 0, 0)],
                              [(1, 2), (3, 4)]), "overlap")
        self.assert_code(bars([(0, 0, 0), (4, 0, 0), (2, 0, 0), (2, 0, 1)],
                              [(1, 2), (3, 4)]), "interior_node")
        for a,b in [(0,1), (0,2), (1,2)]:
            p = [[0, 0, 0] for _ in range(4)]
            p[0][a], p[1][a], p[2][b], p[3][b] = -1, 1, -2, 2
            obj = bars(p, [(1, 2), (3, 4)], 5)
            self.assert_code(obj, "crossing")
            p[2][3-a-b] = p[3][3-a-b] = 0.75
            obj2 = bars(p, [(1, 2), (3, 4)], 5)
            self.assertFalse(any(e['code']=='crossing' for e in grid.audit(obj2)['errors']))

    def test_sweep_against_pairwise_reference(self):
        r = random.Random(7)
        for _ in range(80):
            def lines(n):
                return [(*sorted(r.sample(range(-10, 11), 2)), r.randrange(-10,11), j) for j in range(n)]
            h, v = lines(35), lines(23)
            expected = {i for low, high, x, i in v if
                        any(a < x < b and low < y < high for a, b, y, j in h)}
            self.assertEqual(expected, {i for _, i in grid.crossings(h, v)})

    def test_bad_parameters(self):
        for key, value in [('systemLabel', 6), ('spansX', []), ('spansY', [1]),
                           ('heights', [-1]), ('supports', []), ('supports', ['Y']),
                           ('divisions', {'columns': -1}), ('divisions', {'beamsX': [1]}),
                           ('sections', {'columns': 2, 'beamsX': 1}), ('selfWeight', True),
                           ('selfWeight', '1,1'), ('spansX', [float('inf')]),
                           ('description', 'я'*256), ('loadValues', False), ('origin', [0,1,0])]:
            with self.subTest(key=key):
                params = example()
                params[key] = value
                with self.assertRaises(ValueError):
                    grid.build(params)
        large = example(5)
        large.update(spansX=[4]*500, spansY=[5]*500, heights=[3]*500)
        with self.assertRaises(ValueError):
            grid.build(large)

    def test_cli_no_overwrite(self):
        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder) / "build"
            cmd = [sys.executable, "-B", str(ROOT / "scripts" / "grid.py")]
            def call(*args, expected):
                r = subprocess.run(cmd + [str(v) for v in args], capture_output=True)
                self.assertEqual(r.returncode, expected, r.stderr)
                return json.loads(r.stdout.decode("ascii"))
            self.assertEqual(call('build', ROOT / "references" / 'grid-2.json', out, expected=0)['status'], 'ok')
            saved = (out/'model.json').read_bytes()
            self.assertEqual(call('build', ROOT / "references" / 'grid-5.json', out, expected=1)['status'], 'error')
            self.assertEqual((out/'model.json').read_bytes(), saved)
            self.assertEqual(call('audit', out/'model.json', expected=0)['elementCount'], 19)
            duplicate = out/'duplicate.json'
            duplicate.write_text('{"nodes":[],"nodes":[]}', encoding="utf-8")
            self.assertEqual(call('audit', duplicate, expected=1)['status'], 'error')
            invalid = stick()
            invalid["assignments"] = []
            duplicate.write_text(json.dumps(invalid), encoding="utf8")
            self.assertEqual(call('audit', duplicate, expected=1)['errors'][0]['code'], 'missing_assignment')


if __name__ == "__main__":
    unittest.main()
