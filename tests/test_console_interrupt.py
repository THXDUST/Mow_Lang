import contextlib
import io
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "src"))
import mowlang


class ConsoleInterruptTests(unittest.TestCase):
  def run_main(self, paths, **patches):
    state = mowlang.GLOBALS.copy()
    current_token = mowlang.CURRENT_TOKEN
    output = io.StringIO()
    try:
      mowlang.GLOBALS["FILE_PATHS"] = paths
      mowlang.GLOBALS["LINES"] = []
      mowlang.CURRENT_TOKEN = None
      with contextlib.redirect_stdout(output), patch("builtins.input", **patches):
        with self.assertRaises(SystemExit) as exit_result:
          mowlang.Main()
      self.assertEqual(exit_result.exception.code, 1)
      self.assertIn("KeyboardInterruptError: Keyboard forced interruption.", output.getvalue())
      self.assertNotIn("Traceback", output.getvalue())
    finally:
      mowlang.GLOBALS.clear()
      mowlang.GLOBALS.update(state)
      mowlang.CURRENT_TOKEN = current_token

  def test_interrupt_at_console_prompt(self):
    self.run_main([], side_effect=KeyboardInterrupt)

  def test_end_of_input_exits_console_cleanly(self):
    state = mowlang.GLOBALS.copy()
    try:
      mowlang.GLOBALS["FILE_PATHS"] = []
      with contextlib.redirect_stdout(io.StringIO()), patch("builtins.input", side_effect=EOFError):
        self.assertIsNone(mowlang.Main())
    finally:
      mowlang.GLOBALS.clear()
      mowlang.GLOBALS.update(state)

  def test_interrupt_during_console_execution(self):
    with patch.object(mowlang, "Run", side_effect=KeyboardInterrupt):
      self.run_main([], return_value="PRINTL(1);")

  def test_interrupt_while_opening_file(self):
    with patch.object(mowlang, "OpenFile", side_effect=KeyboardInterrupt):
      self.run_main(["program.mow"])


if __name__ == "__main__":
  unittest.main()
