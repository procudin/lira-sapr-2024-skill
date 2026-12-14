"""Число сечений для проверки полноты выгрузки усилий."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
from check_rsn import input_sections


class SectionTests(unittest.TestCase):
    def test_default(self):
        self.assertEqual(input_sections("1; Test/ 2; 2/", [1, 2]), {1: 2, 2: 2})

    def test_ranges(self):
        header = "2; 2/ 4;\n3:1 4 ;\n9:2 - 3 ;/ 8; 1/"
        self.assertEqual(input_sections(header, range(1, 5)), {1:3, 2:9, 3:9, 4:3})

    def test_unknown_or_repeated_member(self):
        for item in ("5:4", "3:3-1", "3:1-2;9:2", "1:1", "3:1-2-3"):
            with self.subTest(item=item), self.assertRaises(ValueError):
                input_sections(f"4; {item};/", [1,2,3])
