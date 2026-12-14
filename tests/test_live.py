"""Каждый сценарий Live запускается в своём процессе на имитации COM."""
from pathlib import Path
import subprocess
import tempfile
import unittest


class LiveTests(unittest.TestCase):
    def run_scenario(self, scenario, *options):
        with tempfile.TemporaryDirectory() as tmp:
            result = subprocess.run(
                ["pwsh", "-NoProfile", "-NonInteractive", "-File",
                 str(Path(__file__).with_name("live.ps1")), "-Scenario", scenario, *options],
                cwd=tmp, capture_output=True, timeout=30, encoding="utf-8", errors="replace")
        self.assertEqual(result.returncode, 0, result.stderr or result.stdout)

    def test_cached_inspection_leaves_manual_edit_unsaved(self):
        """Просмотр из кеша не сохраняет правку пользователя."""
        self.run_scenario("CachedRead")

    def test_temporary_table_read_finalizes_working_copy(self):
        """После чтения временной таблицы сохраняется только служебная копия."""
        self.run_scenario("TemporaryTable")

    def test_switching_tabs_blocks_save(self):
        """Смена вкладки между чтением и сохранением исключает запись в обе схемы."""
        self.run_scenario("TabSwitch")

    def test_save_during_solve_rejects_outdated_results(self):
        """При Ctrl+S во время расчёта старая версия результата не привязывается к новым данным."""
        self.run_scenario("SavedDuringSolve")

    def test_failed_refresh_does_not_restore_old_coordinates(self):
        """После неудачного обновления старые координаты не возвращаются как актуальные."""
        self.run_scenario("FailedRefresh")

    def test_plate_cannot_receive_bar_hinge_in_same_patch(self):
        """Смена типа элемента на плиту исключает присвоение ему стержневого шарнира."""
        self.run_scenario("HingeOnPlate")

    def test_manual_edit_blocks_outdated_load_import(self):
        """Ручные правки после экспорта сохраняются независимо от нажатия Ctrl+S."""
        for state in ("Saved", "Unsaved"):
            with self.subTest(state=state):
                self.run_scenario("DuringImport", "-Edit", state)

    def test_sync_requires_explicit_unsaved_opt_in(self):
        """Несохранённые правки остаются в рабочей вкладке до явного подхвата."""
        self.run_scenario("UnsavedSync")

    def test_series_stops_after_first_unfinished_case(self):
        """При остановке и тайм-ауте сохраняются сведения о вкладке и первом варианте."""
        for status in ("timeout", "stopped"):
            with self.subTest(status=status):
                self.run_scenario("Series", "-Status", status)

    def test_complete_series_points_to_last_result(self):
        """Успешная серия связывает активную вкладку с результатом последнего варианта."""
        self.run_scenario("Series", "-Status", "ok")
