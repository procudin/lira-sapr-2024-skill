"""Офлайн-проверка генератора плит, запуск python -B test_slab.py."""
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
    return slab.read_json(ROOT / "references" / "slab.json")


class TestSlab(unittest.TestCase):
    def assert_code(self, obj, code):
        result = slab.audit(obj)
        self.assertEqual(result["status"], "error")
        self.assertIn(code, [e["code"] for e in result["errors"]], result)

    def test_uniform(self):
        m, g = slab.build(plan())
        r = slab.audit(m)
        self.assertEqual(r["status"], "ok")
        self.assertEqual((r["nodeCount"], r["elementCount"], r["areaM2"], r["supportCount"]),
                         (99, 80, 20, 36))
        self.assertEqual(m["elements"][0], [1,11,"1, 2, 12, 13"])
        self.assertEqual(m["elements"][-1], [80,11,"87, 88, 98, 99"])
        self.assertEqual(g["boundary"], g["supports"])
        for c in g["cells"]:
            eid = c["element"]
            self.assertEqual(tuple(map(int, m["elements"][eid-1][2].split(','))), tuple(c["nodes"]))

    def test_irregular(self):
        p = plan()
        p["x"] = {"spans":[2,4,3], "origin":-2, "divisions":[1,2,4]}
        p["y"] = [-1.5, 0, 3.25]
        p["supports"] = {"edges":{"left":"fixed", "top":["Z"]},
                         "nodes":[{"i":4,"j":2,"dofs":"pinned"}, {"i":1,"j":2,"dofs":[]}]}
        m,g = slab.build(p)
        r = slab.audit(dict(systemLabel=3, tables=m, units=dict(geometry=0)))
        self.assertEqual(r["status"], "ok")
        self.assertEqual(r["areaM2"], 9*4.75)
        self.assertEqual([a["coordinate"] for a in g["axesX"]], [-2,0,2,4,4.75,5.5,6.25,7])
        self.assertNotIn(9,g["supports"])
        self.assertIn(12,g["supports"])
        self.assertEqual(m["restraints"][0], [1,None,None,1,1,1,None,None])

    def test_void(self):
        p = plan()
        p["openings"] = [{"i":[3,4],"j":[4,5]}]
        m,g = slab.build(p)
        result = slab.audit(m)
        self.assertEqual(result["status"], "ok")
        self.assertEqual(result["areaM2"], 19)
        self.assertEqual(len(m["nodes"]), 98)
        self.assertEqual(len(m["elements"]), 76)
        self.assertEqual(len(g["boundary"]), 44)
        self.assertNotIn((4,5), {(v["i"],v["j"]) for v in g["joints"]})
        self.assertEqual({n[0] for n in m["nodes"]}, {n for c in g["cells"] for n in c["nodes"]})
        p["supports"]["nodes"] = [{"i":4,"j":5,"dofs":"pinned"}]
        with self.assertRaises(ValueError):
            slab.build(p)

    def test_bad_order(self):
        m, _ = slab.build(plan())
        m["elements"][0][2] = "1, 2, 13, 12"
        self.assert_code(m, "order_or_shape")
        m["elements"][0][2] = "1, 1, 12, 13"
        self.assert_code(m, "invalid_nodes")
        m["elements"][0][2] = m["elements"][1][2]
        self.assert_code(m, "duplicate_element")

    def test_overlap(self):
        m,_ = slab.build(plan())
        m["elements"][0][2] = "1, 3, 12, 14"
        self.assert_code(m, "overlap")
        self.assert_code(m, "hanging_node")

    def test_supports(self):
        p=plan()
        p["supports"] = {"edges":{"bottom":"pinned"}}
        self.assert_code(slab.build(p)[0], "free_component")
        p["supports"] = {"nodes":[{"i":4, "j":2, "dofs":"fixed"}]}
        m,_ = slab.build(p)
        self.assertEqual(slab.audit(m)["status"], "ok")
        m["restraints"][0][1] = 1
        self.assert_code(m, "invalid_restraint")

    def test_bad_assignments_nodes(self):
        m,_ = slab.build(plan())
        m["assignments"][0][1] = 2
        m["nodes"].append([100, 8, 8, 0])
        self.assert_code(m, 'unknown_section')
        self.assert_code(m, 'isolated_node')
        m["nodes"][-1] = [100, 0, 0, 0]
        self.assert_code(m, 'coincident_nodes')

    def test_bad_plans(self):
        for key, value in [("systemLabel",2), ("selfWeight",True), ("x",[1,0]),
                           ("y",{"spans":[2],"divisions":-1}),("stiffnesses",[]),
                           ("supports",{"edges":{"top":["X"]}}),("supports",{}),
                           ("openings",[{"i":[1,10],"j":[1,8]}]),
                           ("openings",[{"i":[2,11],"j":[1,1]}]),
                           ("openings",[{"i":[3,4],"j":[2,2]}]*2)]:
            p=plan()
            p[key] = value
            with self.subTest(field=key, value=value):
                with self.assertRaises(ValueError):
                    slab.build(p)

    def test_sweep(self):
        rnd=random.Random(22)
        for _ in range(100):
            rects = [(*sorted(rnd.sample(range(-10,11),2)),*sorted(rnd.sample(range(-10,11),2)),i)
                     for i in range(25)]
            expected = any(max(a,e) < min(b,f) and max(c,g) < min(d,h)
                          for a,b,c,d,i in rects for e,f,g,h,j in rects if i < j)
            self.assertEqual(bool(list(slab.overlaps(rects))), expected)
        self.assertFalse(list(slab.overlaps([(0,2,0,3,1), (2,4,0,3,2), (0,4,3,4,3)])))

    def test_cli(self):
        with tempfile.TemporaryDirectory() as folder:
            out=Path(folder)/"build"
            cli = [sys.executable,'-B',str(ROOT / "scripts" / 'slab.py')]
            def run(args, code):
                proc=subprocess.run(cli+args,capture_output=True)
                self.assertEqual(proc.returncode,code,proc.stderr)
                return json.loads(proc.stdout.decode('ascii'))
            args=['build',str(ROOT / "references" / 'slab.json'),str(out)]
            self.assertEqual(run(args,0)['status'],'ok')
            saved = (out/'model.json').read_bytes()
            self.assertEqual(run(args,1)['status'],'error')
            self.assertEqual((out/'model.json').read_bytes(),saved)
            self.assertEqual(run(['audit',str(out/'model.json')],0)['status'],'ok')


if __name__ == "__main__":
    unittest.main()
