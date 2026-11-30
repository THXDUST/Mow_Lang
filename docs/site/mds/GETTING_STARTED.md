# Getting Started with MowLang

Welcome to MowLang! This guide will help you get up and running with the language.

## Installation & Setup

### Prerequisites
- Python 3.7 or higher

### Running MowLang Programs

```powershell
# Basic execution
python src/mowlang.py myprogram.mow

# With debug mode
python src/mowlang.py myprogram.mow --debug

# From terminal
cd path/to/MowLang
python src/mowlang.py [file] [--debug]
```

## Your First Program

Create a file named `hello.mow`:

```mowlang
PRINTL("Hello, World!");
```

Run it:
```powershell
python src/mowlang.py hello.mow
```

## Basic Concepts

### Variables and Types

MowLang is a **statically-typed** language. Declare variables with their type:

```mowlang
INT age = 25;
FLOAT height = 1.75;
STR name = "Alice";
BOOL isStudent = TRUE;
```

See [TYPES.md](TYPES.md) for all available types.

### Printing Output

```mowlang
PRINT("No newline");     // No newline at end
PRINTL("With newline");  // Adds newline
```

### Comments

```mowlang
// Single-line comment

/* Multi-line
   comment block */
```

## Control Flow

The basics:

```mowlang
// If-Else
IF (age >= 18) {
    PRINTL("Adult");
} ELSE {
    PRINTL("Minor");
}

// While Loop
WHILE (count < 10) {
    PRINTL(count);
    count = count + 1;
}

// For Loop
FOR (INT i = 0; i < 10; i = i + 1) {
    PRINTL(i);
}
```

See [CONTROL_FLOW.md](CONTROL_FLOW.md) for complete details.

## Functions

Define reusable functions:

```mowlang
FUNCTION INT add(a: INT, b: INT) {
    RETURN(a + b);
}

FUNCTION VOID greet(name: STR) {
    PRINTL("Hello, " + name);
}

// Call them
INT result = add(5, 3);
greet("Alice");
```

See [FUNCTIONS.md](FUNCTIONS.md) for advanced features.

## Exception Handling

Handle errors gracefully:

```mowlang
TRY {
    INT age = READ("Enter age: ");
} CATCH (TypeError e) {
    PRINTL("Please enter a number");
} FINALLY {
    PRINTL("Done");
}
```

See [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) for complete guide.

## Classes (OOP)

Create classes with properties and methods:

```mowlang
CLASS Person {
    STR name;
    INT age;
    
    FUNCTION VOID introduce() {
        PRINTL("I'm " + this.name);
    }
}

Person alice;
alice.name = "Alice";
alice.age = 30;
alice.introduce();
```

See [LANGUAGE.md](LANGUAGE.md) for OOP details.

## Modules & Imports

Use built-in modules:

```mowlang
IMPORT("MATH");
INT result = MATH.ABS(-42);
FLOAT root = MATH.SQRT(16.0);
```

Or import your own files:

```mowlang
IMPORT("utils.mow");
```

See [IMPORTS.md](IMPORTS.md) for details.

## Next Steps

1. Check out [EXAMPLES.md](EXAMPLES.md) for practical examples
2. Read [LANGUAGE.md](LANGUAGE.md) for complete language reference
3. See [CONTROL_FLOW.md](CONTROL_FLOW.md) for loops and conditionals
4. Learn [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) for error handling
5. Explore the `examples*.mow` files in the root directory

## Quick Reference

| Task | Document |
|------|-----------|
| Learn syntax | [GETTING_STARTED.md](GETTING_STARTED.md) (you are here) |
| Complete reference | [LANGUAGE.md](LANGUAGE.md) |
| Types and values | [TYPES.md](TYPES.md) |
| Functions | [FUNCTIONS.md](FUNCTIONS.md) |
| Loops and conditionals | [CONTROL_FLOW.md](CONTROL_FLOW.md) |
| Exception handling | [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) |
| Imports and modules | [IMPORTS.md](IMPORTS.md) |
| Code examples | [EXAMPLES.md](EXAMPLES.md) |

Happy coding! 🎉
