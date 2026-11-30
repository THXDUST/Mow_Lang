"""Regression coverage for interpreter error reporting."""
import unittest

from test_function_statements import run_mow


class ErrorRegressionTests(unittest.TestCase):
  def assert_mow_error(self, source, message):
    result = run_mow(source)
    output = result.stdout + result.stderr
    self.assertNotEqual(result.returncode, 0, output)
    self.assertIn(message, output)
    self.assertNotIn("Traceback (most recent call last)", output)

  def test_loop_control_outside_loop(self):
    for keyword in ("BREAK", "CONTINUE"):
      with self.subTest(keyword=keyword):
        self.assert_mow_error(f"{keyword};\n", f"{keyword} outside loop")

  def test_undefined_name_preserves_type_and_catch(self):
    result = run_mow('''
TRY {
  PRINTL("value: " + missing);
} CATCH (NameError e) {
  PRINTL("caught name error");
}
''')
    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
    self.assertEqual(result.stdout.splitlines(), ["caught name error"])
    self.assert_mow_error('PRINTL("value: " + missing);\n', "NameError: Variable 'missing' not defined")

  def test_numeric_literal_methods_and_decimals(self):
    result = run_mow('''
PRINTL(-42.ABS());
PRINTL((-42).ABS());
PRINTL(3.14);
PRINTL((-3.5).ABS());
PRINTL(-3.5.ABS());
''')
    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
    self.assertEqual(result.stdout.splitlines(), ["42", "42", "3.14", "3.5", "3.5"])

  def test_invalid_string_list_multiplication(self):
    self.assert_mow_error('STR s = "hello";\nLIST result = s * [1, 2, 3];\n', "Invalid operation '*' for strings")

  def test_recursion_limit(self):
    self.assert_mow_error('FUNCTION INT recurse(n: INT) { RETURN(recurse(n)); }\nrecurse(10);\n', "Maximum recursion depth exceeded")

  def test_loop_control_inside_nested_conditional(self):
    result = run_mow('''
INT n = 0;
WHILE (n < 5) {
  n = n + 1;
  IF (n == 1) { CONTINUE; }
  IF (n == 3) { BREAK; }
  PRINTL(n);
}
PRINTL("done");
''')
    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
    self.assertEqual(result.stdout.splitlines(), ["2", "done"])


if __name__ == "__main__":
  unittest.main()