"""
Comprehensive Test Runner for MowLang
Executes all test suites and reports results
"""

import subprocess
import sys
import os
import time
from pathlib import Path

# Colors for output
class Colors:
    GREEN = '\033[92m'
    RED = '\033[91m'
    YELLOW = '\033[93m'
    BLUE = '\033[94m'
    RESET = '\033[0m'
    BOLD = '\033[1m'

def print_header(text):
    print(f"\n{Colors.BOLD}{Colors.BLUE}{'='*60}{Colors.RESET}")
    print(f"{Colors.BOLD}{Colors.BLUE}{text:^60}{Colors.RESET}")
    print(f"{Colors.BOLD}{Colors.BLUE}{'='*60}{Colors.RESET}\n")

def print_success(text):
    print(f"{Colors.GREEN}✓ {text}{Colors.RESET}")

def print_error(text):
    print(f"{Colors.RED}✗ {text}{Colors.RESET}")

def print_warning(text):
    print(f"{Colors.YELLOW}⚠ {text}{Colors.RESET}")

def run_test(test_file, test_name):
    """Run a single test file and return success status and execution time"""
    print(f"\n{Colors.BOLD}Running: {test_name}{Colors.RESET}")
    print(f"File: {test_file}")
    print("-" * 60)
    
    start_time = time.time()
    
    try:
        result = subprocess.run(
            ["python", "src/mowlang.py", test_file],
            capture_output=True,
            text=True,
            timeout=30
        )
        
        elapsed_time = time.time() - start_time
        
        if result.returncode == 0:
            print(result.stdout)
            print_success(f"{test_name} PASSED ({elapsed_time:.2f}s)")
            return True, elapsed_time
        else:
            print(result.stdout)
            print(result.stderr)
            print_error(f"{test_name} FAILED (exit code: {result.returncode}) ({elapsed_time:.2f}s)")
            return False, elapsed_time
            
    except subprocess.TimeoutExpired:
        elapsed_time = time.time() - start_time
        print_error(f"{test_name} TIMEOUT (>30s)")
        return False, elapsed_time
    except Exception as e:
        elapsed_time = time.time() - start_time
        print_error(f"{test_name} ERROR: {str(e)} ({elapsed_time:.2f}s)")
        return False, elapsed_time

def main():
    print_header("MOWLANG COMPREHENSIVE TEST SUITE")
    
    # Test definitions
    tests = [
        ("tests/comprehensive_test.mow", "Comprehensive Feature Test"),
        ("tests/stress_test.mow", "Stress Test"),
    ]
    
    results = []
    total_time = 0
    
    # Run all tests
    for test_file, test_name in tests:
        if not os.path.exists(test_file):
            print_warning(f"Test file not found: {test_file}")
            results.append((test_name, None, 0))
            continue
            
        success, elapsed = run_test(test_file, test_name)
        results.append((test_name, success, elapsed))
        if success is not None:
            total_time += elapsed
    
    # Print summary
    print_header("TEST SUMMARY")
    
    passed = sum(1 for _, result, _ in results if result is True)
    failed = sum(1 for _, result, _ in results if result is False)
    skipped = sum(1 for _, result, _ in results if result is None)
    total = len(results)
    
    print(f"Total Tests: {total}")
    print_success(f"Passed: {passed}")
    if failed > 0:
        print_error(f"Failed: {failed}")
    if skipped > 0:
        print_warning(f"Skipped: {skipped}")
    print(f"Total Execution Time: {Colors.BOLD}{total_time:.2f}s{Colors.RESET}")
    
    print("\nDetailed Results:")
    for test_name, result, elapsed in results:
        if result is True:
            print_success(f"  {test_name} ({elapsed:.2f}s)")
        elif result is False:
            print_error(f"  {test_name} ({elapsed:.2f}s)")
        else:
            print_warning(f"  {test_name} (skipped)")
    
    # Exit code
    if failed > 0:
        print(f"\n{Colors.RED}{Colors.BOLD}TESTS FAILED{Colors.RESET}")
        sys.exit(1)
    else:
        print(f"\n{Colors.GREEN}{Colors.BOLD}ALL TESTS PASSED!{Colors.RESET}")
        sys.exit(0)

if __name__ == "__main__":
    main()
