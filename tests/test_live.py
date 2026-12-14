"""Проверка PowerShell-сценариев на имитации COM."""
from pathlib import Path
import subprocess
import tempfile
import unittest


class LiveTests(unittest.TestCase):
    def test_powershell_contract(self):
        with tempfile.TemporaryDirectory() as tmp:
            result = subprocess.run(
                ["pwsh", "-NoProfile", "-NonInteractive", "-File",
                 str(Path(__file__).with_name("live.ps1")), "-Scratch", tmp],
                capture_output=True, timeout=30, encoding="utf-8", errors="replace")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("Live OK", result.stdout)
