"""Проверка групп и развёрнутого плана без обращения к ЛИРЕ."""
from pathlib import Path
import sys
import json
import os
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import grid
import prepare
import slab


class StudyTests(unittest.TestCase):
    def assert_support_targets(self, model):
        expected = [r[0] for r in model["restraints"]]
        free = next(n for n, *_ in model["nodes"] if n not in expected)
        model["restraints"].append([free, None, "", None, "", None, "", None])
        model["restraints"][0] = [model["restraints"][0][0]] + [
            "1" if v == 1 else v for v in model["restraints"][0][1:]
        ]
        load = dict(kind="node", axis="Z", value=5, targets="supports")
        case = dict(id=1, name="Опоры", loads=[load])
        loads = dict(mode="extend" if "selfWeight" in model else "replace",
                     units="kN", cases=[case])
        _, groups, plan, audit = prepare.prepare(dict(model=model, loads=loads))
        self.assertEqual(audit["supportCount"], len(expected))
        self.assertCountEqual(groups["supports"], expected)
        self.assertEqual(plan["cases"][0]["loads"][0]["targets"], sorted(expected))

    def test_frame_supports(self):
        self.assert_support_targets(prepare.read(ROOT / "references" / "frame.json"))

    def test_slab_supports(self):
        model, _ = slab.build(prepare.read(ROOT / "references" / "slab.json"))
        self.assert_support_targets(model)

    def test_geometry_units(self):
        for module, spec in ((grid, "grid-2.json"), (slab, "slab.json")):
            model, _ = module.build(prepare.read(ROOT / "references" / spec))
            for wrapped in (True, False):
                with self.subTest(model=spec, wrapped=wrapped):
                    data = (dict(systemLabel=model["systemLabel"], tables=model)
                            if wrapped else dict(model))
                    data["units"] = {"geometry": 2}
                    with self.assertRaises(ValueError):
                        module.audit(data)
                    data["units"]["geometry"] = 0
                    self.assertEqual(module.audit(data)["status"], "ok")

    def test_dry_run_series(self):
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
            self.assertFalse(reply["session"]["started"])
            self.assertEqual(len(reply["items"]), len(names))
            self.assertFalse(list(Path(tmp).rglob("*.lir")))
            fields = ("systemLabel", "nodeCount", "elementCount", "supportCount",
                      "cases", "rsu", "rsn")
            actual = [tuple(item["audit"][k] for k in fields) for item in reply["items"]]
            self.assertEqual(actual, [(2,5,4,2,7,7,5), (2,5,4,2,7,7,5),
                                      (5,32,40,6,7,7,8), (3,99,80,36,4,4,3)])
