# Exception Formatting & Handling Improvements

## Changes Made

### 1. Exception Formatting ✅
- Added `MowLangException()` function in `MowDebug.py` to format `MowException` with the standard error report style
- Uncaught `MowException` now display with the same beautiful formatting as interpreter errors:
  ```
  <---------- ERROR REPORT ---------->
  MowLang File: "file.mow", Line X, Char Y:
  |code line|
       ^^^^^
  Error during execution:
     ExceptionType: message
  <------------------------------------>
  ```

### 2. Exception Handling in Main Loop ✅
- Updated `Main()` function in `mowlang.py` to catch uncaught `MowException` and format them properly
- Proper error reporting with file name, line number, and error message

## Behavior

### User-Thrown Exceptions (Catchable) ✅
```mowlang
TRY {
    THROW MyError("Custom message");
} CATCH (MyError e) {
    PRINTL("Caught: " + e);  // Works!
}
```
**Result**: Exception is caught and formatted when uncaught

### Interpreter Errors (NOT Catchable) ⚠️
```mowlang
TRY {
    PRINTL(undefined_variable);  // Name Error
} CATCH (Exception e) {
    PRINTL("Won't execute");  // Never reached
}
```
**Result**: Interpreter error halts execution immediately (not catchable)

## Rationale

- **User Exceptions (THROW)**: These are intentional error conditions in your program logic. Example: division by zero check.
- **Interpreter Errors**: These are bugs in your code (undefined variables, type mismatches, syntax errors). They should be fixed, not caught.

This design matches standard programming language behavior (Java, C#, Python, etc.).

## Test Files

Created test file: `tests/exception_vs_errors.mow`
- Demonstrates the difference between catchable exceptions and interpreter errors
- Shows proper exception handling usage

## Files Modified

1. **src/MowDebug.py** - Added `MowLangException()` function
2. **src/MowImports.py** - Imported `MowLangException`
3. **src/mowlang.py** - Added exception handler in `Main()`

## Example Output

### Before (Unformatted):
```
Traceback (most recent call last):
  ...
MowTypes.MowException: ErrorType: message
```

### After (Formatted):
```
<---------- ERROR REPORT ---------->
MowLang File: "test.mow", Line 5, Char 10:
|THROW MyError("test");|
            ^

Error during execution:
   MyError: test
<------------------------------------>
```

## Conclusion

Exceptions thrown with `THROW` are now properly formatted when uncaught, providing clear error reporting consistent with the interpreter's style. This makes debugging easier and provides a better user experience.
