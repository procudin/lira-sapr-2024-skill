"""Сравнение ручных правок со снимком открытой рабочей схемы."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
from live_diff import compare


def inputs(*loads, units="tf", length="m", rsu=()):
    return dict(units=units, length=length, loads=list(loads), rsuRows=list(rsu))


def uniform(value, direction=3):
    return dict(case=2, target=1, code=16, direction=direction, values=[value, 0, 0, 0])


class SyncTests(unittest.TestCase):
    def test_missing_baseline_is_unknown(self):
        """Без старых строк РСН, РСУ, сечений и нагрузок сравнить можно только узлы."""
        nodes = [[1, 0, 0, 0], [2, 4, 0, 3]]
        snapshot = {"tables": {"nodes": nodes}}
        now = dict(nodes=nodes, rsn=[dict(name="G", factors=[1, 1])], table22=[[1, 3]])
        diff = compare(snapshot, now, inputs(uniform(1)))
        self.assertEqual(diff["compared"], ["nodes"])
        self.assertCountEqual(diff["unknown"], ["rsn", "table22", "loads", "rsuRows"])
        self.assertEqual(diff["delta"], {})

    def test_unit_change_prevents_numeric_comparison(self):
        """При смене единиц силы или длины сравнение значений нагрузок и РСУ недоступно."""
        baseline = dict(tables={}, inputs=inputs(uniform(1), units="tf", length="m"))
        for change in (dict(units="kN"), dict(length="mm")):
            with self.subTest(change=change):
                diff = compare(baseline, {}, inputs(uniform(2), **change))
                self.assertCountEqual(diff["unknown"], ["loads", "rsuRows"])
                self.assertEqual(diff["delta"], {})

    def test_reordered_nodes_and_loads_are_unchanged(self):
        """Смена порядка строк при прежних номерах узлов и нагрузках не меняет модель."""
        nodes = [[1, 0, 0, 0], [2, 4, 0, 3]]
        baseline = dict(tables=dict(nodes=nodes), inputs=inputs(uniform(1), uniform(2)))
        diff = compare(baseline, dict(nodes=nodes[::-1]), inputs(uniform(2), uniform(1)))
        self.assertEqual(diff["counts"], {})
        self.assertCountEqual(diff["compared"], ["nodes", "loads", "rsuRows"])

    def test_changes_are_matched_by_node_number(self):
        """Удаление узла 1, перенос узла 2 и добавление узла 3 различаются по номерам."""
        old = [[1, 0, 0, 0], [2, 4, 0, 3]]
        new = [[3, 0, 0, 0], [2, 5, 0, 3]]
        diff = compare(dict(tables=dict(nodes=old)), dict(nodes=new), inputs())
        self.assertEqual(diff["counts"]["nodes"], dict(added=1, changed=1, removed=1))
        self.assertEqual(diff["delta"]["nodes"], {
            "added": [dict(id=3, before=None, after=new[0])],
            "removed": [dict(id=1, before=old[0], after=None)],
            "changed": [dict(id=2, before=old[1], after=new[1])],
        })

    def test_combination_and_section_changes_preserve_previous_values(self):
        """Подхват сохраняет значения до и после изменения коэффициентов РСУ, РСН и числа сечений."""
        old = dict(rsn=[dict(name="G+Q", factors=[1, 1])], table22=[[7, 3]])
        new = dict(rsn=[dict(name="G+Q", factors=[1, 0.85])], table22=[[7, 9]])
        baseline = dict(tables=old, inputs=inputs(rsu=[[1, 1.0]]))
        diff = compare(baseline, new, inputs(rsu=[[1, 1.2]]))
        for table, key, before, after in (
            ("rsuRows", 1, [1, 1.0], [1, 1.2]),
            ("rsn", 1, old["rsn"][0], new["rsn"][0]),
            ("table22", 7, [7, 3], [7, 9]),
        ):
            with self.subTest(table=table):
                self.assertEqual(diff["delta"][table], dict(
                    added=[], removed=[], changed=[dict(id=key, before=before, after=after)]))

    def test_repeated_load_is_counted_twice(self):
        """Две одинаковые нагрузки на одном стержне остаются двумя записями."""
        baseline = dict(tables={}, inputs=inputs(uniform(1), uniform(2)))
        diff = compare(baseline, {}, inputs(uniform(1), uniform(2), uniform(1)))
        self.assertEqual(diff["delta"]["loads"]["changed"], [{
            "id": dict(case=2, target=1, code=16, direction=3),
            "before": [[1, 0, 0, 0], [2, 0, 0, 0]],
            "after": [[1, 0, 0, 0], [1, 0, 0, 0], [2, 0, 0, 0]],
        }])

    def test_direction_change_removes_old_and_adds_new_load(self):
        """При переносе нагрузки с Z на X удаляется привязка к Z и появляется привязка к X."""
        baseline = dict(tables={}, inputs=inputs(uniform(1, direction=3)))
        diff = compare(baseline, {}, inputs(uniform(1, direction=1)))
        self.assertEqual(diff["counts"]["loads"], dict(added=1, removed=1, changed=0))
        self.assertEqual(diff["delta"]["loads"]["removed"][0]["id"]["direction"], 3)
        self.assertEqual(diff["delta"]["loads"]["added"][0]["id"]["direction"], 1)

    def test_duplicate_node_id_blocks_comparison(self):
        """Узел с двумя разными строками координат по одному номеру нельзя сравнить однозначно."""
        with self.assertRaisesRegex(ValueError, "nodes.*номера строк повторяются"):
            compare(dict(tables={"nodes": []}), {"nodes": [[1, 0, 0, 0], [1, 4, 0, 0]]}, inputs())
