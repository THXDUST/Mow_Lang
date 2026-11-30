# Imports and Modules in MowLang

Guide to importing and using modules in MowLang.

## Table of Contents

1. [Built-in Modules](#built-in-modules)
2. [MATH Module](#math-module)
3. [Custom Modules](#custom-modules)
4. [Import Statements](#import-statements)
5. [Module Organization](#module-organization)

## Built-in Modules

MowLang provides built-in modules with common functionality.

### Importing Built-in Modules

```mowlang
IMPORT("MATH");  // Capital letters for built-in modules
```

Then use functions with module prefix:

```mowlang
INT result = MATH.ABS(-42);
```

## MATH Module

Mathematical functions and constants.

### Available Functions

| Function | Description | Example |
|----------|-------------|---------|
| `ABS(x)` | Absolute value | `MATH.ABS(-5)` returns `5` |
| `SQRT(x)` | Square root | `MATH.SQRT(16.0)` returns `4.0` |
| `POW(x, y)` | Power: x^y | `MATH.POW(2, 3)` returns `8` |
| `MIN(a, b)` | Minimum | `MATH.MIN(5, 3)` returns `3` |
| `MAX(a, b)` | Maximum | `MATH.MAX(5, 3)` returns `5` |
| `CEIL(x)` | Round up | `MATH.CEIL(3.2)` returns `4` |
| `FLOOR(x)` | Round down | `MATH.FLOOR(3.7)` returns `3` |
| `ROUND(x)` | Round to nearest | `MATH.ROUND(3.5)` returns `4` |
| `SIN(x)` | Sine (radians) | `MATH.SIN(0)` returns `0.0` |
| `COS(x)` | Cosine (radians) | `MATH.COS(0)` returns `1.0` |
| `TAN(x)` | Tangent (radians) | `MATH.TAN(0)` returns `0.0` |
| `LOG(x)` | Natural logarithm | `MATH.LOG(2.718)` returns ~`1.0` |
| `EXP(x)` | e^x | `MATH.EXP(1.0)` returns ~`2.718` |

### Examples

```mowlang
IMPORT("MATH");

// Absolute value
INT abs_val = MATH.ABS(-42);
PRINTL(abs_val);  // 42

// Square root
FLOAT root = MATH.SQRT(25.0);
PRINTL(root);  // 5.0

// Min and Max
INT smaller = MATH.MIN(10, 20);
INT larger = MATH.MAX(10, 20);
PRINTL(smaller);  // 10
PRINTL(larger);   // 20

// Powers
INT squared = MATH.POW(5, 2);
PRINTL(squared);  // 25

// Rounding
FLOAT num = 3.7;
INT up = MATH.CEIL(num);    // 4
INT down = MATH.FLOOR(num); // 3
INT nearest = MATH.ROUND(num); // 4
```

### Trigonometry

```mowlang
IMPORT("MATH");

FLOAT pi = 3.14159;
FLOAT sin_val = MATH.SIN(pi / 2.0);
FLOAT cos_val = MATH.COS(0.0);
FLOAT tan_val = MATH.TAN(pi / 4.0);

PRINTL(sin_val);  // ~1.0
PRINTL(cos_val);  // 1.0
PRINTL(tan_val);  // ~1.0
```

### Logarithms and Exponentials

```mowlang
IMPORT("MATH");

FLOAT e = 2.71828;
FLOAT exp_val = MATH.EXP(1.0);    // ~2.718
FLOAT log_val = MATH.LOG(e);      // ~1.0

PRINTL(exp_val);
PRINTL(log_val);
```

## TIME Module

Import with `IMPORT("TIME");`.

### TIME.TIME

Pass any number of separate, case-sensitive field selectors to return a list
in the requested order, including repeated selectors. Alternatively, pass one
format string such as `"D/T/Y S"` to return a string with the selected values
inserted at their positions.

| Selector | Value |
|----------|-------|
| `"H"` | Hour (0–23) |
| `"M"` | Minute (0–59) |
| `"S"` | Second (0–59) |
| `"m"` | Millisecond (0–999) |
| `"Y"` | Year |
| `"T"` | Month (1–12) |
| `"D"` | Day of month (1–31) |

Optionally pass one timezone anywhere among the arguments: `"LTZ"` uses the
device's local timezone (the default), `"UTZ"` uses GMT 0, and an integer
from -23 to 23 specifies a fixed offset from GMT in hours. A timezone adds
no element to the result. No field selectors returns `[]`.

Selectors are also available as constants: `TIME.H`, `TIME.m`, `TIME.LTZ`, etc.

In a format string, each selector character is replaced by its numeric value;
other characters (such as spaces, slashes, colons and dots) are preserved.
By default, `FULL` mode pads month, day, hour and minute to two digits and
milliseconds to three digits. Year, seconds and other values keep their natural
width. Pass `"TRIMMED"` as a separate argument after the format string to omit
that padding. A single selector such as `"Y"` still returns a list.
Format strings cannot be mixed with separate selectors or other format strings.
The timezone and format mode are separate arguments and may appear in either
order after the format string.

```mowlang
IMPORT("TIME");
LIST date = TIME.TIME("Y", "D");             // [year, day], local timezone
LIST clock = TIME.TIME("H", "M", "S", "m", "UTZ");
LIST offset = TIME.TIME("Y", "T", "D", "H", -3);
STR formatted = TIME.TIME("D/T/Y S", "LTZ");  // e.g. "30/11/2026 16"
STR timestamp = TIME.TIME("Y/T/D H:M:S.m", -3); // e.g. "2026/01/01 06:01:12.006"
STR compact = TIME.TIME("Y/T/D H:M:S.m", "TRIMMED", -3); // e.g. "2026/1/1 6:1:12.6"
```

### TIME.WAIT

`TIME.WAIT(seconds)` pauses execution; fractional seconds are supported.
Its existing behavior is unchanged.

### TIME.STOPWATCH

Start with `TIME.STOPWATCH("START")` or `TIME.STOPWATCH(TRUE)`.
Stop with `TIME.STOPWATCH("STOP")` or `TIME.STOPWATCH(FALSE)`.
Read elapsed time without stopping with `TIME.STOPWATCH("READ")`.
Repeated reads keep counting from the original start and use the same list
format as stopping. Reading an inactive stopwatch raises an error.
Integers `1` and `0` also start and stop, respectively.

Starting returns no value. Stopping returns elapsed time as a list, ordered
from the largest elapsed unit down to milliseconds. Leading zero units
are omitted; all smaller units are retained, including zeroes:

| Elapsed time | Result |
|--------------|--------|
| 250 milliseconds | `[250]` |
| 10 seconds | `[10, 0]` |
| 1 minute | `[1, 0, 0]` |
| 1 hour | `[1, 0, 0, 0]` |
| 1 day | `[1, 0, 0, 0, 0]` |

The full order is days, hours, minutes, seconds, milliseconds. Days are
24 hours; months and years are excluded because their lengths vary.
Sub-millisecond fractions are truncated. Timing uses a monotonic clock,
so system date or timezone changes do not affect elapsed time.

Starting an active stopwatch or stopping an inactive one raises an error.
After stopping, it can be started again. Each import creates a new stopwatch.

```mowlang
TIME.STOPWATCH("START");
TIME.WAIT(1.25);
LIST partial = TIME.STOPWATCH("READ");  // keeps counting
LIST elapsed = TIME.STOPWATCH("STOP");  // approximately [1, 250]
```

## Custom Modules

### Creating a Module

Create a `.mow` file with functions:

**math_utils.mow:**
```mowlang
// Custom math utilities

FUNCTION INT square(x: INT) {
    RETURN(x * x);
}

FUNCTION INT cube(x: INT) {
    RETURN(x * x * x);
}

FUNCTION FLOAT average(a: FLOAT, b: FLOAT) {
    RETURN((a + b) / 2.0);
}
```

### Importing Custom Modules

```mowlang
IMPORT("math_utils.mow");

INT sq = square(5);
INT cb = cube(3);
FLOAT avg = average(10.0, 20.0);

PRINTL(sq);   // 25
PRINTL(cb);   // 27
PRINTL(avg);  // 15.0
```

### Module Organization

```
project/
├── main.mow
├── utils.mow
├── helpers.mow
└── lib/
    ├── string_utils.mow
    └── file_utils.mow
```

**lib/string_utils.mow:**
```mowlang
FUNCTION BOOL isEmpty(str: STR) {
    RETURN(str == "");
}

FUNCTION INT charCount(str: STR, char: CHAR) {
    INT count = 0;
    INT len = LEN(str);
    FOR (INT i = 0; i < len; i = i + 1) {
        // Count occurrences (if char comparison available)
    }
    RETURN(count);
}
```

**main.mow:**
```mowlang
IMPORT("lib/string_utils.mow");

IF (isEmpty(READ("Enter text: "))) {
    PRINTL("Empty input!");
} ELSE {
    PRINTL("You entered: " + READ("Enter text: "));
}
```

## Import Statements

### Basic Import

```mowlang
// Import built-in module
IMPORT("MATH");

// Import custom module
IMPORT("utils.mow");

// Import from subfolder
IMPORT("lib/helpers.mow");
```

### Multiple Imports

```mowlang
IMPORT("MATH");
IMPORT("utils.mow");
IMPORT("lib/string_utils.mow");

// Now all functions available
INT abs_val = MATH.ABS(-5);
INT result = myFunction();
```

## Module Organization

### Best Practices

1. **Organize by Functionality**
   ```
   project/
   ├── core/
   │   ├── types.mow
   │   └── utils.mow
   ├── math/
   │   ├── algebra.mow
   │   └── geometry.mow
   └── main.mow
   ```

2. **Clear Naming**
   ```mowlang
   // ✅ Good - clear what module contains
   IMPORT("string_utilities.mow");
   IMPORT("database_helpers.mow");
   
   // ❌ Bad - unclear
   IMPORT("stuff.mow");
   IMPORT("misc.mow");
   ```

3. **Single Responsibility**
   ```mowlang
   // string_utils.mow - only string functions
   FUNCTION BOOL isEmpty(str: STR) { ... }
   FUNCTION STR trim(str: STR) { ... }
   FUNCTION STR uppercase(str: STR) { ... }
   ```

4. **Avoid Circular Imports**
   ```mowlang
   // ❌ Bad - circular dependency
   // a.mow imports b.mow
   // b.mow imports a.mow
   
   // ✅ Good - linear import chain
   // main.mow imports lib.mow
   // lib.mow imports utils.mow
   // utils.mow doesn't import anything
   ```

## Common Patterns

### Math Calculations

```mowlang
IMPORT("MATH");

// Calculate distance
FUNCTION FLOAT distance(x1: FLOAT, y1: FLOAT, x2: FLOAT, y2: FLOAT) {
    FLOAT dx = x2 - x1;
    FLOAT dy = y2 - y1;
    FLOAT sum = dx * dx + dy * dy;
    RETURN(MATH.SQRT(sum));
}

FLOAT d = distance(0.0, 0.0, 3.0, 4.0);
PRINTL(d);  // 5.0
```

### Statistics

```mowlang
IMPORT("MATH");

FUNCTION FLOAT average(values: LIST) {
    FLOAT sum = 0.0;
    FOR (CONST val : values) {
        sum = sum + FLOAT(val);
    }
    RETURN(sum / FLOAT(LEN(values)));
}

FUNCTION FLOAT maxValue(values: LIST) {
    FLOAT max = FLOAT(values[0]);
    FOR (INT i = 1; i < LEN(values); i = i + 1) {
        FLOAT val = FLOAT(values[i]);
        IF (val > max) {
            max = val;
        }
    }
    RETURN(max);
}

LIST data = [10, 20, 30, 40, 50];
PRINTL(average(data));  // 30.0
PRINTL(maxValue(data)); // 50.0
```

### Reusable Validators

**validators.mow:**
```mowlang
FUNCTION BOOL isValidEmail(email: STR) {
    RETURN(email != "" && LEN(email) > 5);
}

FUNCTION BOOL isValidAge(age: INT) {
    RETURN(age >= 0 && age <= 150);
}

FUNCTION BOOL isValidPassword(pwd: STR) {
    RETURN(LEN(pwd) >= 8);
}
```

**main.mow:**
```mowlang
IMPORT("validators.mow");

TRY {
    INT age = INT(READ("Age: "));
    IF (isValidAge(age)) {
        PRINTL("Age accepted: " + age);
    } ELSE {
        PRINTL("Age must be 0-150");
    }
} CATCH (TypeError e) {
    PRINTL("Invalid input");
}
```

## See Also

- [LANGUAGE.md](LANGUAGE.md) - Complete reference
- [GETTING_STARTED.md](GETTING_STARTED.md) - Introduction
- [FUNCTIONS.md](FUNCTIONS.md) - Function definitions
- [TYPES.md](TYPES.md) - Type system
