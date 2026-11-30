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
