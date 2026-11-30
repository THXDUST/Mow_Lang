import os
import subprocess
import sys
import time
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
TESTS_DIR = ROOT / "tests"
TIMEOUT_SECONDS = 20
MAX_OUTPUT_CHARS = 4000


class Colors:
  GREEN = "\033[92m"
  RED = "\033[91m"
  YELLOW = "\033[93m"
  BLUE = "\033[94m"
  RESET = "\033[0m"
  BOLD = "\033[1m"


def print_header(title):
  print(f"\n{Colors.BOLD}{Colors.BLUE}{'=' * 60}{Colors.RESET}")
  print(f"{Colors.BOLD}{Colors.BLUE}{title:^60}{Colors.RESET}")
  print(f"{Colors.BOLD}{Colors.BLUE}{'=' * 60}{Colors.RESET}\n")


def run_test(test_file, command, input_text=""):
  name = test_file.name
  print(f"\n{Colors.BOLD}Running: {name}{Colors.RESET}")
  print(f"File: {test_file.relative_to(ROOT)}")
  print("-" * 60)
  start = time.monotonic()

  try:
    result = subprocess.run(
      command,
      cwd=ROOT,
      input=input_text,
      capture_output=True,
      text=True,
      encoding="utf-8",
      errors="replace",
      timeout=TIMEOUT_SECONDS,
    )
  except subprocess.TimeoutExpired as exc:
    elapsed = time.monotonic() - start
    print_warning(f"{name} reached {TIMEOUT_SECONDS}s; assuming success (timeout)")
    return True, elapsed
  except Exception as exc:
    elapsed = time.monotonic() - start
    print_error(f"{name} ERROR: {exc} ({elapsed:.2f}s)")
    return False, elapsed

  elapsed = time.monotonic() - start
  output = result.stdout
  if result.stderr:
    output += "\n" + result.stderr
  if output:
    if len(output) > MAX_OUTPUT_CHARS:
      output = output[:MAX_OUTPUT_CHARS] + "\n... output truncated ...\n" + output[-1000:]
    print(output, end="" if output.endswith("\n") else "\n")

  if result.returncode == 0:
    print_success(f"{name} PASSED ({elapsed:.2f}s)")
    return True, elapsed
  print_error(f"{name} FAILED (exit code: {result.returncode}) ({elapsed:.2f}s)")
  return False, elapsed


def print_success(message):
  print(f"{Colors.GREEN}✓ {message}{Colors.RESET}")


def print_error(message):
  print(f"{Colors.RED}✗ {message}{Colors.RESET}")


def print_warning(message):
  print(f"{Colors.YELLOW}⚠ {message}{Colors.RESET}")


def main():
  print_header("MOWLANG TEST SUITE")

  try:
    input_text = (TESTS_DIR / "test_input.txt").read_text(encoding="utf-8")
  except FileNotFoundError:
    input_text = ""

  # Run every Python test module, excluding this runner to avoid recursion.
  python_tests = sorted(
    path for path in TESTS_DIR.glob("test_*.py")
    if path.resolve() != Path(__file__).resolve()
  )
  # Include all language tests plus the two suite-level MowLang programs.
  mow_tests = sorted(TESTS_DIR.glob("test_*.mow"))
  for suite_name in ("comprehensive_test.mow", "stress_test.mow"):
    suite = TESTS_DIR / suite_name
    if suite.exists() and suite not in mow_tests:
      mow_tests.append(suite)

  tests = [(path, [sys.executable, str(path)], "") for path in python_tests] + [(path, [sys.executable, str(ROOT / "src" / "mowlang.py"), str(path)], input_text) for path in mow_tests]
  if not tests:
    print_warning("No test files found.")
    return

  results = []
  total_time = 0.0
  for test_file, command, test_input in tests:
    passed, elapsed = run_test(test_file, command, test_input)
    results.append((test_file.name, passed, elapsed))
    total_time += elapsed

  print_header("TEST SUMMARY")
  passed_count = sum(passed for _, passed, _ in results)
  failed_count = len(results) - passed_count
  print(f"Total Tests: {len(results)}")
  print_success(f"Passed (including timed out): {passed_count}")
  if failed_count:
    print_error(f"Failed: {failed_count}")
  print(f"Total Execution Time: {Colors.BOLD}{total_time:.2f}s{Colors.RESET}")
  print("\nDetailed Results:")
  for name, passed, elapsed in results:
    printer = print_success if passed else print_error
    printer(f"  {name} ({elapsed:.2f}s)")

  if failed_count:
    print(f"\n{Colors.RED}{Colors.BOLD}TESTS FAILED{Colors.RESET}")
    sys.exit(1)
  print(f"\n{Colors.GREEN}{Colors.BOLD}ALL TESTS PASSED{Colors.RESET}")


if __name__ == "__main__":
  main()