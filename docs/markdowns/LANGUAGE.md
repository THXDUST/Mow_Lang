# MowLang Language Reference

Complete language specification and feature overview.

## Table of Contents

1. [Syntax Overview](#syntax-overview)
2. [Data Types](#data-types)
3. [Variables and Declarations](#variables-and-declarations)
4. [Operators](#operators)
5. [Control Flow](#control-flow)
6. [Functions](#functions)
7. [Classes and OOP](#classes-and-oop)
8. [Exception Handling](#exception-handling)
9. [Imports and Modules](#imports-and-modules)
10. [Built-in Functions](#built-in-functions)

## Syntax Overview

MowLang uses a C-like syntax with explicit type declarations:

```mowlang
// Program structure
IMPORT("module");

CLASS MyClass {
    // Properties and methods
}

FUNCTION INT main() {
    // Code
    RETURN(0);
}
```

## Data Types

### Primitive Types

| Type | Description | Example |
|------|-------------|---------|
| `INT` | 32-bit integer | `42`, `-5`, `0` |
| `FLOAT` | Floating-point number | `3.14`, `-2.5`, `0.0` |
| `STR` | Text string | `"hello"`, `"world"` |
| `BOOL` | Boolean value | `TRUE`, `FALSE` |
| `CHAR` | Single character | `'a'`, `'Z'`, `'1'` |
| `VOID` | No value (functions only) | N/A |

### Collection Types

| Type | Description | Example |
|------|-------------|---------|
| `LIST` | Ordered collection | `[1, 2, 3]`, `["a", "b"]` |
| `DICT` | Key-value pairs | `{"name": "Alice", "age": 30}` |

## Variables and Declarations

### Basic Declaration

```mowlang
INT x;           // Declare, uninitialized
INT x = 42;      // Declare and initialize
FLOAT pi = 3.14;
STR name = "Bob";
BOOL flag = TRUE;
```

### Constants

```mowlang
CONST INT MAX_SIZE = 100;
CONST STR APP_NAME = "MowLang";
```

### List and Dict

```mowlang
LIST myList = [1, 2, 3, 4];
DICT myDict = {"key1": "value1", "key2": "value2"};

// Access elements
INT first = myList[0];      // Get first element
STR val = myDict["key1"];   // Get by key
```

## Operators

### Arithmetic

```mowlang
INT a = 10;
INT b = a + 5;    // Addition
INT c = a - 3;    // Subtraction
INT d = a * 2;    // Multiplication
INT e = a / 2;    // Division
INT f = a ^ 2;    // Power (exponentiation)
```

### Relational

```mowlang
a < b    // Less than
a > b    // Greater than
a <= b   // Less or equal
a >= b   // Greater or equal
a == b   // Equal
a != b   // Not equal
```

### Logical

```mowlang
a && b   // Logical AND
a || b   // Logical OR
!a       // Logical NOT
```

### String Operations

```mowlang
STR greeting = "Hello" + " " + "World";  // Concatenation
STR msg = "Value: " + 42;                 // Auto-convert to string
```

## Control Flow

### If-Else

```mowlang
IF (age >= 18) {
    PRINTL("Adult");
} ELSE IF (age >= 13) {
    PRINTL("Teen");
} ELSE {
    PRINTL("Child");
}
```

### While Loop

```mowlang
INT i = 0;
WHILE (i < 10) {
    PRINTL(i);
    i = i + 1;
}
```

### For Loop

```mowlang
// C-style for loop
FOR (INT i = 0; i < 10; i = i + 1) {
    PRINTL(i);
}

// Iterate over list
FOR (CONST item : LIST([1, 2, 3])) {
    PRINTL(item);
}

// Iterate over dict (key, value)
FOR (CONST key, CONST value : DICT({"a": 1, "b": 2})) {
    PRINTL(key + " => " + value);
}
```

### Break and Continue

```mowlang
FOR (INT i = 0; i < 10; i = i + 1) {
    IF (i == 5) {
        BREAK;  // Exit loop
    }
    IF (i == 2) {
        CONTINUE;  // Skip to next iteration
    }
    PRINTL(i);
}
```

### Labels and Goto

```mowlang
LABEL("start");
PRINTL("Looping");
IF (condition) {
    GOTO("start");
}
```

## Functions

### Basic Function

```mowlang
FUNCTION INT add(a: INT, b: INT) {
    RETURN(a + b);
}

FUNCTION VOID greet(name: STR) {
    PRINTL("Hello, " + name);
}

// Call
INT result = add(5, 3);
greet("Alice");
```

### Default Parameters

```mowlang
FUNCTION INT multiply(a: INT, b: INT = 2) {
    RETURN(a * b);
}

INT r1 = multiply(5);      // Uses b = 2
INT r2 = multiply(5, 3);   // Uses b = 3
```

### Static/Const Functions

```mowlang
FUNCTION STATIC INT getMaxSize() {
    RETURN(100);
}

FUNCTION CONST INT getValue() {
    RETURN(42);
}
```

### Recursion

```mowlang
FUNCTION INT factorial(n: INT) {
    IF (n <= 1) {
        RETURN(1);
    }
    RETURN(n * factorial(n - 1));
}
```

## Classes and OOP

### Class Definition

```mowlang
CLASS Person {
    STR name;
    INT age;
    
    FUNCTION VOID setName(newName: STR) {
        this.name = newName;
    }
    
    FUNCTION VOID setAge(newAge: INT) {
        this.age = newAge;
    }
    
    FUNCTION VOID introduce() {
        PRINTL("I am " + this.name + ", " + this.age + " years old");
    }
}
```

### Creating Instances

```mowlang
Person alice;
alice.name = "Alice";
alice.age = 30;
alice.introduce();

Person bob;
bob.setName("Bob");
bob.setAge(25);
bob.introduce();
```

### Methods

Methods are functions defined inside a class. Use `this` to access instance properties:

```mowlang
CLASS Calculator {
    INT memory = 0;
    
    FUNCTION INT add(value: INT) {
        this.memory = this.memory + value;
        RETURN(this.memory);
    }
}

Calculator calc;
calc.add(5);   // memory = 5
calc.add(10);  // memory = 15
```

## Exception Handling

### Try-Catch-Finally

```mowlang
TRY {
    INT age = READ("Enter age: ");
    PRINTL("Your age: " + age);
} CATCH (TypeError e) {
    PRINTL("Invalid input: " + e);
} CATCH (Exception e) {
    PRINTL("An error occurred: " + e);
} FINALLY {
    PRINTL("Done");
}
```

### Throwing Exceptions

```mowlang
FUNCTION INT validateAge(age: INT) {
    IF (age < 0) {
        THROW RuntimeException("Age cannot be negative");
    }
    IF (age > 150) {
        THROW RuntimeException("Age seems unrealistic");
    }
    RETURN(age);
}
```

### Exception Types

- `TypeError` - Type conversion failed
- `NameError` - Variable/function not found
- `RuntimeError` - General runtime error
- `ValueError` - Invalid value
- `SyntaxError` - Syntax error in code
- `KeyboardInterruptError` - User interrupt (Ctrl+C)

See [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) for details.

## Imports and Modules

### Built-in Modules

```mowlang
IMPORT("MATH");

// Use with module prefix
INT abs_val = MATH.ABS(-42);
FLOAT root = MATH.SQRT(16.0);
FLOAT max_val = MATH.MAX(10.0, 20.0);
```

### Custom Modules

```mowlang
// In utils.mow
FUNCTION INT double(x: INT) {
    RETURN(x * 2);
}

// In main.mow
IMPORT("utils.mow");
INT result = double(21);
```

See [IMPORTS.md](IMPORTS.md) for complete module reference.

## Built-in Functions

### I/O

```mowlang
PRINT("text");           // Print without newline
PRINTL("text");          // Print with newline
STR input = READ("~> ");  // Read from user
```

### Type Conversion

```mowlang
INT num = INT("42");
FLOAT dec = FLOAT("3.14");
STR text = STR(42);
```

### Debugging

```mowlang
BREAKPOINT();  // Stop execution for debugging
```

### Program Control

```mowlang
EXIT(0);       // Exit with code
```

### Evaluation

```mowlang
INT result = EVAL("2 ** 8");  // Evaluate Python expression
```

## More Information

- For getting started: [GETTING_STARTED.md](GETTING_STARTED.md)
- For control flow details: [CONTROL_FLOW.md](CONTROL_FLOW.md)
- For type details: [TYPES.md](TYPES.md)
- For functions: [FUNCTIONS.md](FUNCTIONS.md)
- For exception handling: [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md)
- For imports: [IMPORTS.md](IMPORTS.md)
- For examples: [EXAMPLES.md](EXAMPLES.md)
