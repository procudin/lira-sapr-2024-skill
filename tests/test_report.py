"""Потеря строк результатов должна быть видна даже без check.json."""
import json
from pathlib import Path
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import report


class ReportTests(unittest.TestCase):
    def setUp(self):
        scope = tempfile.TemporaryDirectory()
        self.addCleanup(scope.cleanup)
        self.folder = Path(scope.name)
        self.model = dict(systemLabel=2, nodes=[[1,0,0,0],[2,4,0,0]], elements=[[1,10,"1,2"]],
                          cases=[[1,"Балка"]], table22=[[1,3]],
                          units=dict(geometry=0, displacements=2, force=4, forceLength=0))
        (self.folder / "t.5_1.full.csv").write_text(
            "Id;Code;ЗАГР;СУПЭЛЕМ;УЗЕЛ;X;Z;\n1;1;1;0;1;0;0;\n2;1;1;0;2;0;-0.1;\n",
            encoding="utf-8")

    def read_report(self, sections):
        (self.folder / "model.json").write_text(json.dumps(self.model), encoding="utf-8")
        lines = ["Id;Code;ЗАГР;СУПЭЛЕМ;ЭЛЕМ;СЕЧ;N;MY;"]
        lines += [f"{i};1;1;0;1;{s};0;1;" for i, s in enumerate(sections, 1)]
        (self.folder / "t.6_1.full.csv").write_text("\n".join(lines), encoding="utf-8")
        return report.load(self.folder)

    def test_complete(self):
        self.assertFalse(self.read_report([1, 2, 3])["warnings"])

    def test_lost_or_wrong_section(self):
        for sections in ([1], [1, 3], [1, 2, 4]):
            with self.subTest(sections=sections):
                self.assertTrue(self.read_report(sections)["warnings"])

    def test_duplicate(self):
        with self.assertRaises(ValueError):
            self.read_report([1, 2, 2])

    def test_entire_case_missing(self):
        self.model["cases"].append([2, "Отсутствует"])
        self.assertTrue(self.read_report([1, 2, 3])["warnings"])
