"""Проверка групп и развёрнутого плана без обращения к ЛИРЕ."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import grid
import prepare
import slab


def support_load(model):
    """Добавляем 5 кН по Z на каждую опору модели с собственным весом."""
    load = dict(kind="node", axis="Z", value=5, targets="supports")
    case = dict(id=1, name="Опоры", loads=[load])
    loads = dict(mode="extend", units="kN", cases=[case])
    _, groups, plan, audit = prepare.prepare(dict(model=model, loads=loads))
    targets = plan["cases"][0]["loads"][0]["targets"]
    return groups["supports"], targets, audit["supportCount"]


class StudyTests(unittest.TestCase):
    def test_support_load_ignores_free_frame_joint(self):
        """Сила приложена к заделкам 1 и 5, хотя в таблице связей также есть свободный узел 2."""
        model = prepare.read(ROOT / "references" / "frame.json")
        model["restraints"] = [
            [1, "1", "", "1", "", "1", "", ""],
            [2, None, "", None, "", None, "", None],
            [5, 1, None, 1, None, 1, None, None],
        ]
        self.assertEqual(support_load(model), ([1, 5], [1, 5], 2))

    def test_support_load_only_on_plate_perimeter(self):
        """На сетке 11 × 9 нагружаются 36 узлов периметра, внутренний узел 13 свободен."""
        model, _ = slab.build(prepare.read(ROOT / "references" / "slab.json"))
        model["restraints"].append([13, None, "", None, "", None, "", None])
        perimeter = [row * 11 + col + 1 for row in range(9) for col in range(11)
                     if row in (0, 8) or col in (0, 10)]
        self.assertEqual(support_load(model), (perimeter, perimeter, 36))

    def test_geometry_audit_requires_metres_for_both_snapshot_formats(self):
        """Аудит понимает метры и отклоняет миллиметры в снимке и в ответе inspect."""
        for module, spec in ((grid, "grid-2.json"), (slab, "slab.json")):
            model, _ = module.build(prepare.read(ROOT / "references" / spec))
            for wrapped in (True, False):
                with self.subTest(model=spec, wrapped=wrapped):
                    data = (dict(systemLabel=model["systemLabel"], tables=model)
                            if wrapped else dict(model))
                    data["units"] = {"geometry": 2}
                    with self.assertRaisesRegex(ValueError, "координаты в метрах"):
                        module.audit(data)
                    data["units"]["geometry"] = 0
                    self.assertEqual(module.audit(data)["status"], "ok")

    def test_dry_run_prepares_all_four_models_without_starting_lira(self):
        """Пробный запуск строит модели и сочетания в заданном порядке без записи файлов ЛИРЫ."""
        names = ("study-hinged", "study-hinged6", "study-frame3d", "study-plate")
        script = """
        $ErrorActionPreference='Stop'
        $spec = ($env:SPECS24 -split ',') |
            ForEach-Object {Join-Path $env:ROOT24 "references/$_.json"}
        & "$env:ROOT24/scripts/study.ps1" -Spec $spec -DryRun -Name 'Offline' -OutDir 'series'
        """
        with tempfile.TemporaryDirectory() as tmp:
            result = subprocess.run(
                ["pwsh", "-NoProfile", "-NonInteractive", "-Command", script],
                env=dict(os.environ, ROOT24=str(ROOT), SPECS24=",".join(names)), cwd=tmp, encoding="utf-8",
                capture_output=True, timeout=60, errors="replace")
            self.assertEqual(result.returncode, 0, result.stderr)
            reply = json.loads(result.stdout)
            self.assertEqual(reply["reason"], "dryRun")
            self.assertEqual(reply["session"], {"mode": "Offline", "started": False})
            self.assertEqual(list(Path(tmp).rglob("*.lir")), [])
            fields = ("systemLabel", "nodeCount", "elementCount", "supportCount",
                      "cases", "rsu", "rsn")
            actual = [tuple(item["audit"][k] for k in fields) for item in reply["items"]]
            self.assertEqual(actual, [(2, 5, 4, 2, 7, 7, 5), (2, 5, 4, 2, 7, 7, 5),
                                      (5, 32, 40, 6, 7, 7, 8), (3, 99, 80, 36, 4, 4, 3)])
            for index, span in ((1, 4), (2, 6)):
                path = Path(tmp) / "series" / f"Offline_{index:02d}" / "model.json"
                self.assertEqual(max(row[1] for row in prepare.read(path)["nodes"]), span)
