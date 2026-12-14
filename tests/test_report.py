"""Проверки отчёта, когда нет отдельного заключения check.json."""
import json
from pathlib import Path
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import report


def beam_report(sections, *, expected_sections, cases, displacement_nodes=(1, 2)):
    """Выгрузка загружения 1 для одной балки длиной 4 м."""
    model = dict(systemLabel=2, nodes=[[1, 0, 0, 0], [2, 4, 0, 0]],
                 elements=[[1, 10, "1,2"]], cases=cases, table22=[[1, expected_sections]],
                 units=dict(geometry=0, displacements=2, force=4, forceLength=0))
    with tempfile.TemporaryDirectory() as tmp:
        folder = Path(tmp)
        (folder / "model.json").write_text(json.dumps(model), encoding="utf-8")
        shifts = ["Id;Code;ЗАГР;СУПЭЛЕМ;УЗЕЛ;X;Z;"]
        shifts.extend(f"{i};1;1;0;{n};0;0;" for i, n in enumerate(displacement_nodes, 1))
        (folder / "t.5_1.full.csv").write_text("\n".join(shifts), encoding="utf-8")
        forces = ["Id;Code;ЗАГР;СУПЭЛЕМ;ЭЛЕМ;СЕЧ;N;MY;"]
        forces.extend(f"{i};1;1;0;1;{s};0;1;" for i, s in enumerate(sections, 1))
        (folder / "t.6_1.full.csv").write_text("\n".join(forces), encoding="utf-8")
        return report.load(folder)


class ReportTests(unittest.TestCase):
    INCOMPLETE = "Неполные наборы перемещений или усилий — 1. Пропуски не заменены нулями."

    def test_complete_sections_in_any_order(self):
        """Все три сечения попадают в отчёт в порядке номеров, даже если CSV перемешан."""
        data = beam_report([3, 1, 2], expected_sections=3, cases=[[1, "Балка"]])
        self.assertEqual(data["warnings"], [])
        self.assertEqual([row[:2] for row in data["groups"][0]["f"]], [[1, 1], [1, 2], [1, 3]])

    def test_lost_or_wrong_section(self):
        """Неполный набор усилий отмечается и при замене сечения посторонним номером."""
        for sections in ([1], [1, 3], [1, 2, 4]):
            with self.subTest(sections=sections):
                data = beam_report(sections, expected_sections=3, cases=[[1, "Балка"]])
                self.assertEqual(data["warnings"], [self.INCOMPLETE])
                self.assertEqual([row[1] for row in data["groups"][0]["f"]], sections)

    def test_missing_node_displacement(self):
        """Отсутствующее перемещение узла 2 не подменяется нулём."""
        data = beam_report([1, 2], expected_sections=2, cases=[[1, "Балка"]], displacement_nodes=[1])
        self.assertEqual(data["warnings"], [self.INCOMPLETE])
        self.assertEqual([row[0] for row in data["groups"][0]["u"]], [1])

    def test_duplicate_section(self):
        """Две строки усилий одного сечения в одном загружении делают результат неоднозначным."""
        with self.assertRaisesRegex(ValueError, r"Повтор результата \(1, 1, 2\)"):
            beam_report([1, 2, 2], expected_sections=3, cases=[[1, "Балка"]])

    def test_entire_case_missing(self):
        """Отчёт указывает точный номер пропущенного загружения."""
        data = beam_report([1, 2, 3], expected_sections=3, cases=[[1, "Вес"], [2, "Снег"]])
        self.assertEqual(data["warnings"], ["В выгрузке нет результатов для загружений с номерами [2]."])
