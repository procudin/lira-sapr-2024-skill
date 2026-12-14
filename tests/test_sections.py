"""Число сечений для проверки полноты выгрузки усилий."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
from check_rsn import input_sections


class SectionTests(unittest.TestCase):
    def test_two_end_sections_by_default(self):
        """Без специальных указаний у каждого стержня два концевых сечения."""
        self.assertEqual(input_sections("1; Test/ 2; 2/", [1, 2]), {1: 2, 2: 2})

    def test_ranges_and_individual_members(self):
        """У ригелей 2–3 по девять сечений, у стоек 1 и 4 по три."""
        header = "2; 2/ 4;\n3:1 4 ;\n9:2 - 3 ;/ 8; 1/"
        self.assertEqual(input_sections(header, range(1, 5)), {1: 3, 2: 9, 3: 9, 4: 3})

    def test_invalid_assignment(self):
        """Проверка различает ошибки диапазона, повторное назначение и одно сечение на КЭ."""
        for item, reason in (
            ("5:4", "Неизвестный диапазон КЭ"),
            ("3:3-1", "Неизвестный диапазон КЭ"),
            ("3:1-2;9:2", "Повторное назначение числа сечений для КЭ 2"),
            ("1:1", "Недопустимый номер '1'"),
            ("3:1-2-3", "Неизвестный диапазон КЭ"),
        ):
            with self.subTest(item=item), self.assertRaisesRegex(ValueError, reason):
                input_sections(f"4; {item};/", [1, 2, 3])
