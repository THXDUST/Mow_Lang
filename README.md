# MowLang - Language and Interpreter

A statically-typed, C-like programming language with Python-based interpreter.

## 📚 Documentation

MowLang has comprehensive documentation spread across multiple guides:

| Document | Description |
|----------|-------------|
| **[GETTING_STARTED.md](GETTING_STARTED.md)** | Start here! Introduction and basic concepts |
| **[LANGUAGE.md](LANGUAGE.md)** | Complete language reference with all features |
| **[TYPES.md](TYPES.md)** | Data types and type system |
| **[FUNCTIONS.md](FUNCTIONS.md)** | Function definition and usage |
| **[CONTROL_FLOW.md](CONTROL_FLOW.md)** | Loops, conditionals, and flow control |
| **[EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md)** | Try-catch-finally and error handling |
| **[IMPORTS.md](IMPORTS.md)** | Modules and imports (MATH, custom) |
| **[EXAMPLES.md](EXAMPLES.md)** | Code examples and patterns |
| **[DOCUMENTATION.md](DOCUMENTATION.md)** | 📍 Navigation guide (find what you need) |

## 🚀 Quick Start

Open a terminal in the project folder and run:

```powershell
python src/mowlang.py myprogram.mow [--debug]
```

**Hello World Example:**

Create `hello.mow`:
```mowlang
PRINTL("Hello, World!");
```

Run:
```powershell
python src/mowlang.py hello.mow
```

Output:
```
Hello, World!
```

## ✨ Language Highlights

- **Statically Typed** - All variables have declared types (INT, FLOAT, STR, BOOL, etc.)
- **C-like Syntax** - Familiar syntax with clear structure
- **Exception Handling** - Full try-catch-finally-throw support
- **Object-Oriented** - Classes with properties and methods
- **Functions** - First-class functions with recursion
- **Built-in Modules** - MATH module and custom imports
- **Error Handling** - Robust error reporting with line/column info

## 📖 Feature Summary


## 📖 Feature Summary

### Variables & Types
- Primitive types: `INT`, `FLOAT`, `STR`, `BOOL`, `CHAR`
- Collections: `LIST`, `DICT`
- Type conversion and validation
- Constants with `CONST`

### Control Flow
- If-Else conditionals
- For, While loops
- Break and Continue
- Labels and Goto

### Functions
- Function definition with parameters
- Default parameters
- Return values
- Recursion support
- Local scope

### Object-Oriented Programming
- Classes with properties and methods
- Instance creation and manipulation
- Method calls with `this` reference

### Exception Handling
- `TRY-CATCH-FINALLY` blocks
- `THROW` custom exceptions
- Catchable exception types:
  - TypeError (type conversion)
  - NameError (undefined variables)
  - RuntimeError (general runtime)
  - ValueError (invalid values)
  - SyntaxError (syntax issues)
  - KeyboardInterruptError (Ctrl+C)

### Built-in Functions & Modules
- I/O: `PRINT`, `PRINTL`, `READ`
- Math Module: `SQRT`, `ABS`, `POW`, `SIN`, `COS`, `TAN`, `LOG`, etc.
- Type conversion: `INT()`, `FLOAT()`, `STR()`
- Collection functions: `LEN()`
- Debugging: `BREAKPOINT()`

## 💻 Program Structure

Minimal program:
```mowlang
PRINTL("Hello from MowLang!");
```

With imports:
```mowlang
IMPORT("MATH");

FUNCTION INT double(x: INT) {
    RETURN(x * 2);
}

INT result = double(21);
PRINTL("Result: " + result);
```

With classes and error handling:
```mowlang
CLASS Calculator {
    FUNCTION INT add(a: INT, b: INT) {
        RETURN(a + b);
    }
}

TRY {
    Calculator calc;
    INT sum = calc.add(5, 3);
    PRINTL("5 + 3 = " + sum);
} CATCH (Exception e) {
    PRINTL("Error: " + e);
}
```

## 📋 Cheat Sheet - Keywords
| Keyword | Type | Description |
|---------|------|-------------|
| `INT`, `FLOAT`, `STR`, `BOOL`, `CHAR`, `VOID` | Type | Primitive types |
| `LIST`, `DICT` | Type | Collection types |
| `CONST` | Modifier | Make constant |
| `FUNCTION` | Declaration | Define function |
| `CLASS` | Declaration | Define class |
| `IF`, `ELSE` | Control | Conditionals |
| `FOR`, `WHILE` | Loop | Loop statements |
| `BREAK`, `CONTINUE` | Loop | Loop control |
| `RETURN` | Control | Return from function |
| `TRY`, `CATCH`, `FINALLY` | Exception | Exception handling |
| `THROW` | Exception | Throw exception |
| `LABEL`, `GOTO` | Control | Jumps |
| `PRINT`, `PRINTL` | I/O | Output |
| `READ` | I/O | Input |
| `IMPORT` | Module | Import module |
| `DEFINE` | Config | Config directive |
| `EVAL` | Execution | Execute Python |
| `BREAKPOINT` | Debug | Debug breakpoint |
| `EXIT` | Control | Exit program |

## 🔗 Documentation Map

**Getting Started:**
- New to MowLang? → [GETTING_STARTED.md](GETTING_STARTED.md)
- Need navigation help? → [DOCUMENTATION.md](DOCUMENTATION.md)
- Want a file index? → [DOCUMENTATION_INDEX.md](DOCUMENTATION_INDEX.md)

**Learning the Language:**
- Complete reference → [LANGUAGE.md](LANGUAGE.md)
- Type system → [TYPES.md](TYPES.md)
- Functions → [FUNCTIONS.md](FUNCTIONS.md)
- Control flow → [CONTROL_FLOW.md](CONTROL_FLOW.md)
- Exceptions → [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md)
- Modules → [IMPORTS.md](IMPORTS.md)

**Practical Work:**
- Code examples → [EXAMPLES.md](EXAMPLES.md)
- Run test files in `examples*.mow`

## 🧪 Testing & Debugging

Run with debug mode:
```powershell
python src/mowlang.py myprogram.mow --debug
```

Use `BREAKPOINT()` in code to pause execution and inspect variables.

## 📂 Project Structure

```
MowLang/
├── src/                    # Interpreter source
│   ├── mowlang.py         # Main entry point
│   ├── MowTypes.py        # Type system
│   ├── MowErrors.py       # Error handling
│   ├── MowImports.py      # Module system
│   ├── MowDebug.py        # Debug utilities
│   ├── MowMethods.py      # Method handling
│   └── MowUtils.py        # Utilities
├── tests/                  # Test files
├── examples*.mow          # Example programs
├── README.md             # This file (overview & quick reference)
├── LANGUAGE.md           # Complete language reference
├── TYPES.md              # Type guide
├── FUNCTIONS.md          # Function guide
├── CONTROL_FLOW.md       # Control flow guide
├── EXCEPTION_HANDLING.md # Exception guide
├── IMPORTS.md            # Module guide
├── GETTING_STARTED.md    # Getting started guide
└── EXAMPLES.md           # Code examples
```

## 🤝 Contributing

This project is actively developed. Test files are in the `tests/` directory.

## 🎯 Quick Links

- **[LANGUAGE.md](LANGUAGE.md)** - Complete feature reference
- **[GETTING_STARTED.md](GETTING_STARTED.md)** - Introduction and basics
- **[EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md)** - Error handling
- **[EXAMPLES.md](EXAMPLES.md)** - Code samples
- **[FUNCTIONS.md](FUNCTIONS.md)** - Functions guide
- **[IMPORTS.md](IMPORTS.md)** - Modules guide

### Examples

```mow
LIST arr = [3, 1, 4, 1, 5];
PRINTL(arr.LENGTH());
arr.APPEND(9);
PRINTL(arr.LENGTH());
PRINTL(arr.CONTAINS(3));
PRINTL(arr.COUNT(1));
PRINTL(arr.INDEX(4));
```

## DICT (Dictionary)

Available dictionary methods:

| Method | Parameters | Description |
|--------|-----------|-----------|
| `KEYS()` | - | Returns a list of all keys |
| `VALUES()` | - | Returns a list of all values |
| `ITEMS()` | - | Returns a list of (key, value) pairs |
| `GET(key, default)` | key (STR), default (optional) | Returns the value for the key or a default |
| `POP(key, default)` | key (STR), default (optional) | Removes and returns the value for the key |
| `CLEAR()` | - | Removes all pairs |
| `UPDATE(other)` | other (DICT) | Adds or updates pairs from another dictionary |
| `LENGTH()` | - | Returns the number of pairs |
| `COPY()` | - | Returns a copy of the dictionary |
| `CONTAINS(key)` | key (STR) | Returns 1 if the key exists, otherwise 0 |
| `REMOVE(key)` | key (STR) | Removes the key and returns its value |

### Examples

```mow
DICT person = {"name": "João", "age": "25"};
PRINTL(person.LENGTH());
PRINTL(person.CONTAINS("name"));
PRINTL(person.GET("age"));
```

## INT (Integer)

Available integer methods:

| Method | Parameters | Description |
|--------|-----------|-----------|
| `ABS()` | - | Returns the absolute value |
| `STR()` | - | Converts to string |
| `FLOAT()` | - | Converts to float |
| `BIT_LENGTH()` | - | Returns the number of bits |
| `TO_HEX()` | - | Converts to hexadecimal |
| `TO_BIN()` | - | Converts to binary |
| `TO_OCT()` | - | Converts to octal |

### Examples

```mow
INT num = -42;
PRINTL((-42).ABS());
PRINTL((255).TO_HEX());
PRINTL((8).TO_BIN());
PRINTL((16).TO_OCT());
```

## FLOAT

Available float methods:

| Method | Parameters | Description |
|--------|-----------|-----------|
| `ABS()` | - | Returns the absolute value |
| `STR()` | - | Converts to string |
| `INT()` | - | Converts to integer (truncates) |
| `ROUND(digits)` | digits (INT, optional) | Rounds to a number of decimal places |
| `CEIL()` | - | Rounds up |
| `FLOOR()` | - | Rounds down |

### Examples

```mow
FLOAT val = 3.14159;
PRINTL((-3.14).ABS());
PRINTL(val.ROUND(2));
PRINTL(val.INT());
```

## BOOL (Boolean)

Available boolean methods:

| Method | Parameters | Description |
|--------|-----------|-----------|
| `STR()` | - | Converts to string ("TRUE" or "FALSE") |
| `INT()` | - | Converts to integer (1 or 0) |

### Examples

```mow
INT flag = 1;
PRINTL((flag).INT());
PRINTL((flag).STR());
```

## Important Notes

1. **Parentheses on Literals**  
   To call methods on literals or expressions, always use `(value).method()`.

2. **Variables**  
   Methods can be called directly on variables.

3. **Return Values**  
   Methods return values that can be assigned to variables or used in expressions.

4. **List and Dictionary Mutations**  
   Some methods modify the original structure.

5. **Errors**  
   Using non-existent methods or invalid arguments will raise a runtime error.