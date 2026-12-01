"""Integration tests for opening files from the interactive console."""
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
INTERPRETER = ROOT / "src" / "mowlang.py"


class ConsoleFileTests(unittest.TestCase):
  def test_relative_absolute_and_missing_paths(self):
    with tempfile.TemporaryDirectory() as directory:
      folder = Path(directory)
      program = folder / "my program.mow"
      program.write_text('PRINTL("file executed");\n', encoding="utf-8")
      commands = f'"my program.mow"\n"{program}"\nmissing.mow\nPRINTL("console continues");\n'
      result = subprocess.run([sys.executable, str(INTERPRETER)], cwd=folder,
                              input=commands, capture_output=True, text=True, timeout=10)
      self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
      self.assertEqual(result.stdout.count("file executed"), 2)
      self.assertIn("File not found: missing.mow", result.stdout)
      self.assertIn("console continues", result.stdout)
      self.assertNotIn("Traceback", result.stderr)

  def test_error_refers_to_opened_file(self):
    with tempfile.TemporaryDirectory() as directory:
      program = Path(directory) / "broken.mow"
      program.write_text('PRINTL("before");\nPRINTL(missing);\n', encoding="utf-8")
      result = subprocess.run([sys.executable, str(INTERPRETER)], input=str(program) + "\n",
                              capture_output=True, text=True, timeout=10)
      self.assertNotEqual(result.returncode, 0)
      self.assertIn(str(program), result.stdout)
      self.assertIn("Line 2", result.stdout)
      self.assertIn("NameError", result.stdout)

  def test_import_resolves_relative_to_opened_file(self):
    with tempfile.TemporaryDirectory() as directory:
      folder = Path(directory)
      (folder / "helper.mow").write_text('PRINTL("helper loaded");\n', encoding="utf-8")
      program = folder / "main.mow"
      program.write_text('IMPORT("helper");\nPRINTL("program finished");\n', encoding="utf-8")
      result = subprocess.run([sys.executable, str(INTERPRETER)], cwd=ROOT,
                              input=str(program) + "\n", capture_output=True, text=True, timeout=10)
      self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
      self.assertIn("helper loaded", result.stdout)
      self.assertIn("program finished", result.stdout)

  def test_example_pop_when_console_has_function_with_same_name(self):
    commands = 'FUNCTION LIST POP() { RETURN([1]); }\nexamples/example5.mow\n'
    result = subprocess.run([sys.executable, str(INTERPRETER)], cwd=ROOT,
                            input=commands, capture_output=True, text=True, timeout=10)
    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
    self.assertIn("Result: 30", result.stdout)
    self.assertNotIn("ERROR REPORT", result.stdout)


if __name__ == "__main__":
  unittest.main()
