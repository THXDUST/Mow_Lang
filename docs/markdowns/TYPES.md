# Types in MowLang

Complete guide to MowLang data types and operations.

## Type System Overview

MowLang is **statically typed**, meaning every variable has a declared type at compilation time. This provides:
- Type safety - prevents type errors at runtime
- Better performance - compiler optimizations
- Clear code intent - types document expected values

## Primitive Types

### Integer (INT)

32-bit signed integer values.

```mowlang
INT count = 42;
INT negative = -10;
INT zero = 0;
```

**Operations:**
```mowlang
INT a = 10;
INT b = 3;
INT sum = a + b;        // 13 (addition)
INT diff = a - b;       // 7 (subtraction)
INT product = a * b;    // 30 (multiplication)
INT quotient = a / b;   // 3 (integer division)
INT power = a ^ b;      // 1000 (exponentiation)
```

### Float (FLOAT)

Floating-point numbers for decimal values.

```mowlang
FLOAT pi = 3.14159;
FLOAT temp = -273.15;
FLOAT small = 0.0001;
```

**Operations:**
```mowlang
FLOAT x = 10.5;
FLOAT y = 2.5;
FLOAT result = x / y;       // 4.2 (float division)
FLOAT powered = x ^ 2.0;    // 110.25
```

### String (STR)

Text values enclosed in double quotes.

```mowlang
STR name = "Alice";
STR message = "Hello, World!";
STR empty = "";
```

**String Concatenation:**
```mowlang
STR greeting = "Hello" + " " + "World";  // "Hello World"
STR info = "Age: " + 30;                 // "Age: 30" (auto-convert)
```

**String Operations:**
```mowlang
STR text = "Hello";
INT length = LEN(text);  // Get length
```

### Boolean (BOOL)

Logical true/false values.

```mowlang
BOOL isActive = TRUE;
BOOL isEmpty = FALSE;
BOOL valid = age >= 18;
```

**Operations:**
```mowlang
BOOL a = TRUE;
BOOL b = FALSE;
BOOL and_result = a && b;      // FALSE (AND)
BOOL or_result = a || b;       // TRUE (OR)
BOOL not_result = !a;          // FALSE (NOT)
```

### Character (CHAR)

Single character values.

```mowlang
CHAR letter = 'A';
CHAR digit = '5';
CHAR space = ' ';
```

### Void (VOID)

No type - used only for functions that don't return values.

```mowlang
FUNCTION VOID printMessage() {
    PRINTL("Hello");
    // No RETURN needed
}

FUNCTION INT getValue() {
    RETURN(42);  // Not VOID
}
```

## Collection Types

### List (LIST)

Ordered collection of values (like arrays).

```mowlang
// Create lists
LIST numbers = [1, 2, 3, 4, 5];
LIST strings = ["apple", "banana", "cherry"];
LIST mixed = [1, "two", 3.0];  // Can mix types

// Access elements (0-indexed)
INT first = numbers[0];        // 1
STR second = strings[1];       // "banana"

// Lists in for loops
FOR (CONST item : numbers) {
    PRINTL(item);
}
```

**List Operations:**
```mowlang
LIST items = [1, 2, 3];
INT len = LEN(items);          // 3 (length)
LIST.push(items, 4);           // Add element
```

### Dictionary (DICT)

Key-value pairs (like hash maps).

```mowlang
// Create dictionaries
DICT person = {"name": "Alice", "age": 30, "city": "NYC"};
DICT scores = {"math": 95, "english": 88, "science": 92};

// Access values by key
STR name = person["name"];     // "Alice"
INT math = scores["math"];     // 95

// Iterate over dictionary
FOR (CONST key, CONST value : person) {
    PRINTL(key + " => " + value);
}
```

## Type Conversion

### Implicit Conversions

Some conversions happen automatically:

```mowlang
FLOAT x = 10;      // INT to FLOAT (automatic)
STR msg = "Value: " + 42;  // INT to STR in concatenation
```

### Explicit Conversions

Use type constructor functions:

```mowlang
// String to INT
INT age = INT("25");

// String to FLOAT
FLOAT price = FLOAT("19.99");

// INT to FLOAT
FLOAT decimal = FLOAT(42);

// To String
STR num = STR(100);
STR dec = STR(3.14);
STR flag = STR(TRUE);
```

### Safe Conversions with Exception Handling

```mowlang
TRY {
    INT age = INT(READ("Age: "));
} CATCH (TypeError e) {
    PRINTL("Invalid number: " + e);
}
```

## Type Checking at Runtime

### Checking Types

```mowlang
FUNCTION VOID processValue(val: STR) {
    // val is declared as STR
    PRINTL(val);
}

// Type errors caught at runtime:
TRY {
    INT x = "not_a_number";  // TypeError
} CATCH (TypeError e) {
    PRINTL("Conversion failed");
}
```

## Constants

Mark values as immutable with `CONST`:

```mowlang
CONST INT MAX_SIZE = 100;
CONST STR VERSION = "1.0";
CONST FLOAT PI = 3.14159;
```

## Type Summary Table

| Type | Range/Values | Example | Immutable |
|------|--------------|---------|-----------|
| INT | -2³¹ to 2³¹-1 | `42`, `-5` | No |
| FLOAT | Decimal numbers | `3.14`, `-0.5` | No |
| STR | Text | `"hello"` | No |
| BOOL | TRUE, FALSE | `TRUE` | No |
| CHAR | Single char | `'A'` | No |
| LIST | Ordered collection | `[1, 2, 3]` | No |
| DICT | Key-value pairs | `{"a": 1}` | No |
| VOID | None | N/A | N/A |

## Best Practices

1. **Be explicit about types** - declare with correct type
2. **Use conversion carefully** - catch exceptions for conversions
3. **Use CONST for immutables** - clarify intent
4. **Type mismatches** - compiler catches these
5. **String concatenation** - use `+` operator, auto-converts

## See Also

- [LANGUAGE.md](LANGUAGE.md) - Complete language reference
- [GETTING_STARTED.md](GETTING_STARTED.md) - Introduction
- [FUNCTIONS.md](FUNCTIONS.md) - Function types
- [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - Error handling with types
