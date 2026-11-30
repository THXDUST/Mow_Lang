"""python -m unittest discover -s tests -p test_time_module.py"""

from datetime import datetime, timezone
from pathlib import Path
import subprocess
import sys
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "src"))
from MowTime import TimeModule


class TimeModuleTests(unittest.TestCase):
  def setUp(self):
    self.module = TimeModule()

  def test_fields_order_duplicates_and_milliseconds(self):
    instant = datetime(2026, 12, 31, 23, 59, 58, 123999, timezone.utc)
    with patch("MowTime.datetime") as clock:
      clock.now.return_value = instant
      self.assertEqual(self.module.current_time("Y", "D", "m", "M", "T", "H", "S", "D", "UTZ"), [2026, 31, 123, 59, 12, 23, 58, 31])
      clock.now.assert_called_once_with(timezone.utc)

  def test_offsets_cross_calendar_boundaries(self):
    instant = datetime(2026, 12, 31, 23, 30, tzinfo=timezone.utc)
    with patch("MowTime.datetime") as clock:
      clock.now.return_value = instant
      self.assertEqual(self.module.current_time(2, "Y", "T", "D", "H"), [2027, 1, 1, 1])
      self.assertEqual(self.module.current_time("H", -3), [20])
      self.assertEqual(self.module.current_time("H", 0), [23])

  def test_formatted_time_and_timezone(self):
    instant = datetime(2026, 11, 30, 23, 5, 16, 7000, timezone.utc)
    with patch("MowTime.datetime") as clock:
      clock.now.return_value = instant
      self.assertEqual(self.module.current_time("D/T/Y S", "UTZ"), "30/11/2026 16")
      self.assertEqual(self.module.current_time(2, "D/T/Y H:M:S.m"), "01/12/2026 01:05:16.007")
      self.assertEqual(self.module.current_time("Y-Y", 0), "2026-2026")
      self.assertEqual(self.module.current_time(2, "D/T/Y H:M:S.m", "TRIMMED"), "1/12/2026 1:5:16.7")
      self.assertEqual(self.module.current_time("D/T/Y H:M:S.m", "TRIMMED", "UTZ"), "30/11/2026 23:5:16.7")
      self.assertEqual(self.module.current_time("Y", "UTZ"), [2026])
      clock.now.assert_called_with(timezone.utc)

  def test_formatted_time_defaults_to_local(self):
    with patch("MowTime.datetime") as clock:
      local = clock.now.return_value.astimezone.return_value
      local.day, local.month, local.year = 30, 11, 2026
      local.hour, local.minute, local.second, local.microsecond = 9, 5, 16, 0
      self.assertEqual(self.module.current_time("D/T/Y S"), "30/11/2026 16")
      clock.now.return_value.astimezone.assert_called_with(None)

  def test_format_cannot_be_mixed_with_other_fields(self):
    for args in [("D/T/Y", "H"), ("H", "D/T/Y"), ("D/T/Y", "H:M"), ("D/T/Y", "UTZ", "LTZ"), ("FULL", "D/T/Y"), ("TRIMMED",), ("D/T/Y", "FULL", "TRIMMED")]:
      with self.subTest(args=args), self.assertRaises(ValueError):
        self.module.current_time(*args)

  def test_local_timezone_and_empty_selection(self):
    with patch("MowTime.datetime") as clock:
      local = clock.now.return_value.astimezone.return_value
      local.hour = 9
      self.assertEqual(self.module.current_time("H"), [9])
      clock.now.return_value.astimezone.assert_called_with(None)
      self.assertEqual(self.module.current_time("H", "LTZ"), [9])
      clock.now.return_value.astimezone.assert_called_with(None)
      self.assertEqual(self.module.current_time(), [])

  def test_invalid_time_parameters(self):
    for args in [("h",), (True,), (1.5,), (24,), (-24,), ([],), ("UTZ", "LTZ"), (0, 1)]:
      with self.subTest(args=args), self.assertRaises(ValueError):
        self.module.current_time(*args)

  def test_stopwatch_unit_boundaries_and_lower_zeroes(self):
    for elapsed_ms, expected in [(0, [0]), (999, [999]), (1000, [1, 0]), (10123, [10, 123]), (60000, [1, 0, 0]), (3600000, [1, 0, 0, 0]), (86400000, [1, 0, 0, 0, 0]), (90061001, [1, 1, 1, 1, 1])]:
      with self.subTest(elapsed_ms=elapsed_ms):
        with patch("MowTime.time.perf_counter_ns", side_effect=[500, 500 + elapsed_ms * 1_000_000]):
          self.assertIsNone(self.module.stopwatch("START"))
          self.assertEqual(self.module.stopwatch("STOP"), expected)

  def test_stopwatch_read_keeps_counting_from_original_start(self):
    with patch("MowTime.time.perf_counter_ns", side_effect=[500, 10_000_000_500, 60_000_000_500, 61_250_000_500]):
      self.module.stopwatch("START")
      self.assertEqual(self.module.stopwatch("READ"), [10, 0])
      self.assertEqual(self.module.stopwatch("READ"), [1, 0, 0])
      with self.assertRaises(ValueError):
        self.module.stopwatch("START")
      self.assertEqual(self.module.stopwatch("STOP"), [1, 1, 250])
    with self.assertRaises(ValueError):
      self.module.stopwatch("READ")

  def test_stopwatch_read_requires_start(self):
    with self.assertRaises(ValueError):
      self.module.stopwatch("READ")

  def test_stopwatch_state_and_actions(self):
    with self.assertRaises(ValueError):
      self.module.stopwatch(False)
    for action in ["PAUSE", 2, 1.0, None, []]:
      with self.subTest(action=action), self.assertRaises(ValueError):
        self.module.stopwatch(action)
    with patch("MowTime.time.perf_counter_ns", side_effect=[0, 1000000, 2000000, 4000000]):
      self.module.stopwatch(True)
      with self.assertRaises(ValueError):
        self.module.stopwatch(True)
      with self.assertRaises(ValueError):
        TimeModule().stopwatch(False)
      self.assertEqual(self.module.stopwatch(False), [1])
      self.module.stopwatch(1)
      self.assertEqual(self.module.stopwatch(0), [2])
    with self.assertRaises(ValueError):
      self.module.stopwatch("STOP")

  def test_wait_remains_sleep(self):
    import time
    self.assertIs(self.module.attributes["WAIT"], time.sleep)

  def test_mowlang_integration(self):
    result = subprocess.run([sys.executable, str(ROOT / "src" / "mowlang.py"), str(ROOT / "tests" / "test_time.mow")], capture_output=True, text=True, timeout=10)
    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
    self.assertNotIn("Error", result.stdout + result.stderr)
    self.assertIn("TIME integration passed", result.stdout)


if __name__ == "__main__":
  unittest.main()