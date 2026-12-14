"""Автономная проверка экспорта статических нагрузок из пары model.json и readback.json."""
import copy
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import export_plan as ep
import loadplan as lp


def sample():
    """Два стержня по 2 м вдоль X, два загружения и по одной матрице РСУ и РСН."""
    model = dict(systemLabel=2, version="2024.2.3.0", loadValues=0, sha256="0f" * 32,
                 nodes=[[1, 0, 0, 0], [2, 2, 0, 0], [3, 4, 0, 0]],
                 elements=[[1, 10, "1,2"], [2, 10, "2,3"]],
                 cases=[[1, "Собственный вес", "", "Постоянное ( P)", ""],
                        [2, "Дополнительная", "", "Кратк. доминир.2 ( Pt2)", ""]],
                 rsn=[dict(name="Итог", factors=[1, -0.5])])
    raw = dict(units="tf", length="m", names={"1": "СОБСТВЕННЫЙ ВЕС", "2": "ДОПОЛНИТЕЛЬНАЯ"},
               loads=[dict(target=i, code=16, direction=3, case=1, values=[0.6, 0, 0, 0]) for i in [1, 2, 2, 2, 1]],
               rsuRows=[[0, 0, 0, 0, 0, 0, 0, 1.1, 1, 1, 1, 1, 1, 1],
                        [2, 0, 1, 5, 0, 0, 0, 1.2, 0.35, 1, 0.9, 0.7, 0.5, 1]],
               rsn=copy.deepcopy(model["rsn"]), sha256="0F" * 32)
    raw["loads"] += [dict(target=2, code=7, direction=3, case=2, values=[-0.1, 0.1, 0.2, 1.5]),
                     dict(target=3, code=0, direction=5, case=2, values=[0.7, 0]),
                     dict(target=1, code=6, direction=3, case=2, values=[-0.1, 0, 0, 0])]
    return model, raw


class ExportTests(unittest.TestCase):
    def setUp(self):
        scope = tempfile.TemporaryDirectory()
        self.addCleanup(scope.cleanup)
        self.folder = Path(scope.name)
        self.dest = self.folder / "план.json"

    def save(self, model, raw):
        for name, data in (("model.json", model), ("readback.json", raw)):
            (self.folder / name).write_text(json.dumps(data, ensure_ascii=False), encoding="utf-8-sig")

    def cli(self, *args):
        proc = subprocess.run([sys.executable, "-B", "-X", "utf8", ROOT / "scripts" / "export_plan.py", *args],
                              capture_output=True, timeout=15, check=False)
        return proc.returncode, json.loads(proc.stdout)

    def assert_rejected(self, reason):
        with self.assertRaisesRegex(ValueError, reason):
            ep.export(self.folder, self.dest)
        self.assertFalse(self.dest.exists())

    def test_cli_preserves_multiplicity_axes_and_combinations_in_kn(self):
        """Экспорт в кН сохраняет два повтора на КЭ 1, три на КЭ 2, местные оси и сочетания."""
        self.save(*sample())
        code, result = self.cli(self.folder, self.dest, "--units", "kN")
        self.assertEqual((code, result["status"]), (0, "ok"))
        for flag in ("hashLinked", "fixedLoads", "verified"):
            self.assertIs(result[flag], True, flag)
        self.assertEqual((result["loadCount"], result["groupedLoadCount"]), (8, 6))
        plan = json.loads(self.dest.read_bytes())
        self.assertEqual((plan["mode"], plan["units"]), ("replace", "kN"))
        weight, extra = plan["cases"]
        self.assertEqual(weight["name"], "Собственный вес")
        # Конечные десятичные произведения на 9,80665 кН/тс точно сравнимы после чтения JSON.
        # Привязки 0,1 и 1,5 м остаются в метрах. Порядок целей в группе произволен.
        self.assertCountEqual([(sorted(row["targets"]), row["value"]) for row in weight["loads"]],
                              [([1, 2], 5.88399), ([1, 2], 5.88399), ([2], 5.88399)])
        self.assertCountEqual(extra["loads"], [
            dict(kind="trapezoid", targets=[2], axis="Z", value=-0.980665, system="local",
                 at=0.1, end=1.5, endValue=1.96133),
            dict(kind="node", targets=[3], axis="MY", value=6.864655),
            dict(kind="uniform", targets=[1], axis="Z", value=-0.980665, system="local")])
        self.assertEqual(plan["rsu"], [
            dict(case=1, kind="P", sign=0, group=0, gamma=1.1, long=1, factors=[1] * 5),
            dict(case=2, kind="Pt2", sign=1, group=5, gamma=1.2, long=0.35, factors=[1, .9, .7, .5, 1])])
        self.assertEqual(plan["rsn"], [dict(name="Итог", factors=[1, -.5])])

    def test_cli_preserves_existing_plan(self):
        """При попытке перезаписи команда оставляет прежний план побайтно неизменным."""
        self.save(*sample())
        self.dest.write_bytes(b"old")
        code, obj = self.cli(self.folder, self.dest)
        self.assertEqual((code, obj["status"]), (1, "error"))
        self.assertIn("новый выходной файл .json", obj["error"])
        self.assertEqual(self.dest.read_bytes(), b"old")

    def test_cli_rejects_bad_arguments(self):
        """Неверные аргументы команды дают конкретную причину отказа без записи плана."""
        self.save(*sample())
        txt = self.dest.with_suffix(".txt")
        for args, reason in (((), "Вызов export_plan.py"),
                             ((self.folder, self.dest, "--units", "kg"), "Допустимы единицы tf или kN"),
                             ((self.folder, txt), "новый выходной файл .json")):
            with self.subTest(args=args):
                code, obj = self.cli(*args)
                self.assertEqual((code, obj["status"]), (1, "error"))
                self.assertIn(reason, obj["error"])
                self.assertFalse(txt.exists() or self.dest.exists())

    def test_duplicate_units(self):
        """Два ключа units в readback.json делают единицы нагрузки неоднозначными."""
        self.save(*sample())
        path = self.folder / "readback.json"
        path.write_text('{"units":"kN",' + path.read_text(encoding="utf-8-sig")[1:], encoding="utf-8")
        self.assert_rejected("Дубликат ключа units")

    def test_legacy_pair_warns_about_missing_mode_and_hash(self):
        """Для старой выгрузки нужны предупреждения об отсутствии режима и общей контрольной суммы."""
        model, raw = sample()
        model.pop("loadValues")
        raw.pop("sha256")
        self.save(model, raw)
        result = ep.export(self.folder, self.dest)
        self.assertIs(result["hashLinked"], False)
        warnings = " ".join(result["warnings"])
        self.assertIn("отсутствует loadValues", warnings)
        self.assertIn("Нет общей контрольной суммы", warnings)

    def test_no_rsu_with_or_without_rsn(self):
        """Без РСУ сохраняется заданная РСН, при отсутствии обеих таблиц пустые массивы не создаются."""
        for rsn in ([dict(name="Итог", factors=[1, -.5])], []):
            with self.subTest(rsn=rsn):
                model, raw = sample()
                for case in model["cases"]:
                    case[3] = ""
                raw["rsuRows"] = []
                model["rsn"] = raw["rsn"] = rsn
                self.save(model, raw)
                dest = self.folder / f"rsn-{len(rsn)}.json"
                ep.export(self.folder, dest)
                plan = json.loads(dest.read_bytes())
                self.assertNotIn("rsu", plan)
                if rsn:
                    self.assertEqual(plan["rsn"], rsn)
                else:
                    self.assertNotIn("rsn", plan)

    def test_incompatible_inputs(self):
        """Смешанные исходники и неподдерживаемые параметры схемы останавливают экспорт."""
        for model_changes, raw_changes, reason in (
            (dict(loadValues=1), {}, "только расчётные значения нагрузок"),
            (dict(version="2023.2"), {}, "Требуется выгрузка ЛИРА-САПР 2024"),
            (dict(systemLabel=4), {}, "только статические схемы 2, 3 и 5"),
            ({}, dict(sha256="F" * 64), "Разные SHA-256 исходных моделей"),
            ({}, dict(units="kN"), "исходные единицы tf и m"),
            ({}, dict(additional=["other"]), "Лишние ключи.*additional"),
            ({}, dict(names={"1": "Чужой проект", "2": "ДОПОЛНИТЕЛЬНАЯ"}), "Различаются имена загружения 1"),
            ({}, dict(rsn=[dict(name="Итог", factors=[1, 0])]), "Матрица РСН .* различается"),
        ):
            with self.subTest(model=model_changes, raw=raw_changes):
                model, raw = sample()
                self.save(model | model_changes, raw | raw_changes)
                self.assert_rejected(reason)

    def test_duplicate_model_numbers(self):
        """Повтор номера узла, КЭ или загружения нарушает однозначность привязки."""
        for table in ("nodes", "elements", "cases"):
            with self.subTest(table=table):
                model, raw = sample()
                model[table].append(model[table][0])
                self.save(model, raw)
                self.assert_rejected(f"Повтор номера 1 в {table}")

    def test_inconsistent_case_settings(self):
        """Неполные или противоречивые данные таблицы 25 и документа 8 нельзя перенести без потерь."""
        for table, row, column, value, reason in (
            ("rsuRows", 0, 4, 1, "Дополнительные параметры РСУ 1"),
            ("rsuRows", 0, 3, 5, "содержит взаимоисключающие загружения"),
            ("cases", 1, 3, "Длит. доминир.1 ( Pl1)", "Не совпадают код и вид РСУ 2"),
            ("cases", 1, 3, "Особое", "Не совпадают код и вид РСУ 2"),
            ("cases", 1, 4, "extra", "Дополнительные параметры загружения 2"),
        ):
            with self.subTest(table=table, value=value):
                model, raw = sample()
                data = raw if table == "rsuRows" else model
                data[table][row][column] = value
                self.save(model, raw)
                self.assert_rejected(reason)

    def test_missing_rsu_rows(self):
        """При известных видах двух загружений нужны обе строки РСУ."""
        for count, reason in ((0, "задан вид загружения 1, но документа 8 с РСУ нет"), (1, "Неполная таблица РСУ")):
            with self.subTest(count=count):
                model, raw = sample()
                raw["rsuRows"] = raw["rsuRows"][:count]
                self.save(model, raw)
                self.assert_rejected(reason)

    def test_plate_in_frame(self):
        """В плоской раме КЭ 11 не может подменить стержень КЭ 10."""
        model, raw = sample()
        model["elements"][0][1] = 11
        self.save(model, raw)
        self.assert_rejected("Для схемы 2 нужен КЭ 10")

    def test_invalid_loads(self):
        """Непереносимые значения и привязки должны быть выявлены до создания плана."""
        for row, changes, reason in (
            (0, dict(code=90), "Неподдерживаемый код нагрузки 90"),
            (0, dict(direction=2), "Направление Y вне плоскости XZ"),
            (0, dict(target=9), "требуется стержень КЭ 10 с номером 9"),
            (0, dict(case=5), "Загружение .*целым числом от 1 до 2"),
            (0, dict(values=[0.6, 1, 0, 0]), "Неподдерживаемые параметры нагрузки uniform"),
            (0, dict(values=[0.123456789012345, 0, 0, 0]), "Не воспроизведены значения исходной нагрузки в тс"),
            (5, dict(values=[1, 1, 2, 3]), "Привязка вне длины стержня 2"),
            (6, dict(values=[1, 2]), "Неподдерживаемые параметры нагрузки node"),
            (0, dict(values=[float("nan"), 0, 0, 0]), "Недопустимое число JSON NaN"),
        ):
            with self.subTest(row=row, changes=changes):
                model, raw = sample()
                raw["loads"][row].update(changes)
                self.save(model, raw)
                self.assert_rejected(reason)

    def test_lost_repeat_blocks_export(self):
        """Если обратное развёртывание потеряло один повтор, записывать план нельзя."""
        self.save(*sample())

        def drop_row(plan, geom):
            records, rsu = lp.validate(plan, geom)
            return records[1:], rsu

        with patch.object(ep, "validate", side_effect=drop_row):
            self.assert_rejected("После повторного разбора изменилось количество воздействий")
