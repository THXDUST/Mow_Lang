from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


def run_mow(source):
  with tempfile.TemporaryDirectory() as directory:
    program = Path(directory) / "function_calls.mow"
    program.write_text(source, encoding="utf-8")
    return subprocess.run([sys.executable, str(ROOT / "src" / "mowlang.py"), str(program)], capture_output=True, text=True, encoding="utf-8", errors="replace", timeout=10)


class FunctionStatementTests(unittest.TestCase):
  def test_arguments_nested_calls_and_following_statements(self):
    result = run_mow('''
FUNCTION INT twice(n: INT) { RETURN(n * 2); }
FUNCTION VOID show(a: INT, b: INT) { PRINTL(a); PRINTL(b); }
FUNCTION VOID empty() { PRINTL("empty"); }
show(10, twice(3 + 1));
empty();
PRINTL("after");
''')
    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
    self.assertEqual(result.stdout.splitlines(), ["10", "8", "empty", "after"])

  def test_missing_argument_is_still_an_error(self):
    result = run_mow('FUNCTION VOID show(n: INT) {}\nshow();\n')
    self.assertNotEqual(result.returncode, 0)
    self.assertIn("Missing argument for parameter 'n'", result.stdout + result.stderr)


if __name__ == "__main__":
  unittest.main()