# Functions in MowLang

Comprehensive guide to defining and using functions.

## Table of Contents

1. [Basic Functions](#basic-functions)
2. [Return Types](#return-types)
3. [Parameters](#parameters)
4. [Variable Scope](#variable-scope)
5. [Recursion](#recursion)
6. [Static and Const Functions](#static-and-const-functions)
7. [Function Best Practices](#function-best-practices)

## Basic Functions

### Simple Function

```mowlang
FUNCTION VOID sayHello() {
    PRINTL("Hello!");
}

// Call the function
sayHello();
```

### Function with Parameters

```mowlang
FUNCTION VOID greet(name: STR) {
    PRINTL("Hello, " + name);
}

greet("Alice");   // Output: Hello, Alice
greet("Bob");     // Output: Hello, Bob
```

### Multiple Parameters

```mowlang
FUNCTION VOID printSum(a: INT, b: INT) {
    INT sum = a + b;
    PRINTL(a + " + " + b + " = " + sum);
}

printSum(5, 3);   // Output: 5 + 3 = 8
printSum(10, 20); // Output: 10 + 20 = 30
```

## Return Types

### Returning Values

```mowlang
FUNCTION INT add(a: INT, b: INT) {
    INT result = a + b;
    RETURN(result);
}

INT sum = add(5, 3);
PRINTL(sum);  // 8
```

### Function with FLOAT Return

```mowlang
FUNCTION FLOAT divide(a: FLOAT, b: FLOAT) {
    RETURN(a / b);
}

FLOAT result = divide(10.0, 3.0);
PRINTL(result);  // 3.333...
```

### Returning Strings

```mowlang
FUNCTION STR greetPerson(name: STR) {
    RETURN("Hello, " + name);
}

STR greeting = greetPerson("Alice");
PRINTL(greeting);  // Hello, Alice
```

### Void Return (No Value)

```mowlang
FUNCTION VOID printInfo(name: STR, age: INT) {
    PRINTL("Name: " + name);
    PRINTL("Age: " + age);
}

// Call it - no return value expected
printInfo("Alice", 30);
```

## Parameters

### Parameter Types

All parameters must have explicit types:

```mowlang
FUNCTION VOID processData(
    count: INT,
    rate: FLOAT,
    label: STR,
    active: BOOL
) {
    PRINTL(label + ": " + count + " @ " + rate);
}

processData(100, 0.5, "Items", TRUE);
```

### Default Parameters

```mowlang
FUNCTION VOID greet(name: STR, greeting: STR = "Hello") {
    PRINTL(greeting + ", " + name);
}

greet("Alice");                    // Hello, Alice
greet("Bob", "Hi");               // Hi, Bob
```

### Multiple Defaults

```mowlang
FUNCTION INT calculate(a: INT, b: INT = 10, c: INT = 5) {
    RETURN(a + b + c);
}

INT r1 = calculate(1);         // 1 + 10 + 5 = 16
INT r2 = calculate(1, 20);     // 1 + 20 + 5 = 26
INT r3 = calculate(1, 20, 30); // 1 + 20 + 30 = 51
```

### Const Parameters

```mowlang
FUNCTION VOID display(CONST value: INT) {
    // value is read-only in this function
    PRINTL(value);
}

display(42);
```

## Variable Scope

### Local Variables

Variables declared inside a function are local:

```mowlang
FUNCTION VOID example() {
    INT x = 10;  // Local to this function
    STR name = "Alice";  // Local to this function
}

// ❌ Cannot use x or name outside function
PRINTL(x);  // ERROR: x is not defined
```

### Function Parameters as Local

Parameters are local variables:

```mowlang
FUNCTION INT square(x: INT) {
    // x is only valid inside this function
    INT result = x * x;
    RETURN(result);
}

INT value = square(5);  // x in function is separate from value
```

### Early Return

```mowlang
FUNCTION STR checkNumber(num: INT) {
    IF (num < 0) {
        RETURN("negative");
    }
    IF (num == 0) {
        RETURN("zero");
    }
    RETURN("positive");
}

PRINTL(checkNumber(-5));  // negative
PRINTL(checkNumber(0));   // zero
PRINTL(checkNumber(5));   // positive
```

## Recursion

### Simple Recursion

```mowlang
FUNCTION INT factorial(n: INT) {
    IF (n <= 1) {
        RETURN(1);
    }
    RETURN(n * factorial(n - 1));
}

INT result = factorial(5);  // 120 (5 * 4 * 3 * 2 * 1)
PRINTL(result);
```

### Fibonacci

```mowlang
FUNCTION INT fibonacci(n: INT) {
    IF (n <= 1) {
        RETURN(n);
    }
    RETURN(fibonacci(n - 1) + fibonacci(n - 2));
}

INT fib = fibonacci(7);  // 13
PRINTL(fib);
```

### Tree Traversal Pattern

```mowlang
FUNCTION INT sumList(list: LIST, index: INT) {
    IF (index >= LEN(list)) {
        RETURN(0);
    }
    INT current = list[index];
    INT remaining = sumList(list, index + 1);
    RETURN(current + remaining);
}

INT total = sumList([1, 2, 3, 4, 5], 0);
PRINTL(total);  // 15
```

## Static and Const Functions

### Static Functions

```mowlang
FUNCTION STATIC INT getMaxSize() {
    RETURN(1000);
}

INT limit = getMaxSize();  // 1000
```

### Const Functions

```mowlang
FUNCTION CONST STR getVersion() {
    RETURN("1.0.0");
}

STR version = getVersion();
```

**Note:** STATIC and CONST have the same effect in current MowLang. They indicate the function doesn't modify state.

## Function Best Practices

### 1. Clear Function Names

```mowlang
// ✅ Good - name describes what it does
FUNCTION INT calculateTotal(prices: LIST) {
    INT total = 0;
    FOR (CONST price : prices) {
        total = total + price;
    }
    RETURN(total);
}

// ❌ Bad - unclear name
FUNCTION INT process(x: LIST) {
    INT y = 0;
    FOR (CONST z : x) {
        y = y + z;
    }
    RETURN(y);
}
```

### 2. Single Responsibility

```mowlang
// ✅ Good - one clear purpose
FUNCTION INT validateAge(age: INT) {
    IF (age >= 0 && age <= 150) {
        RETURN(age);
    }
    THROW RuntimeException("Invalid age");
}

// ❌ Bad - does too much
FUNCTION VOID processUser(name: STR, age: INT) {
    // Validates, prints, stores, etc.
}
```

### 3. Use Type Annotations

```mowlang
// ✅ Always specify return type and parameter types
FUNCTION INT add(a: INT, b: INT) {
    RETURN(a + b);
}

// ❌ Don't skip types
FUNCTION add(a, b) {  // ERROR
    RETURN(a + b);
}
```

### 4. Document Complex Functions

```mowlang
// Calculate factorial with bounds checking
FUNCTION INT factorial(n: INT) {
    IF (n < 0) {
        THROW RuntimeException("Negative numbers not allowed");
    }
    IF (n == 0 || n == 1) {
        RETURN(1);
    }
    RETURN(n * factorial(n - 1));
}
```

### 5. Handle Errors with Exceptions

```mowlang
// ✅ Good - validates input and throws on error
FUNCTION FLOAT safeDivide(a: FLOAT, b: FLOAT) {
    IF (b == 0.0) {
        THROW RuntimeException("Division by zero");
    }
    RETURN(a / b);
}

// Use it with error handling
TRY {
    FLOAT result = safeDivide(10.0, 0.0);
} CATCH (RuntimeException e) {
    PRINTL("Error: " + e);
}
```

### 6. Avoid Global State

```mowlang
// ❌ Bad - relies on global state
INT counter = 0;
FUNCTION VOID increment() {
    counter = counter + 1;
}

// ✅ Good - returns value
FUNCTION INT increment(value: INT) {
    RETURN(value + 1);
}

INT count = 0;
count = increment(count);
```

### 7. Use Default Parameters Wisely

```mowlang
// ✅ Good - sensible defaults
FUNCTION STR greet(name: STR, greeting: STR = "Hello") {
    RETURN(greeting + ", " + name);
}

// ✅ Good - multiple defaults
FUNCTION INT range(start: INT, end: INT = 100, step: INT = 1) {
    INT total = 0;
    FOR (INT i = start; i < end; i = i + step) {
        total = total + 1;
    }
    RETURN(total);
}
```

## Common Patterns

### Validation Pattern

```mowlang
FUNCTION INT validateAndProcess(value: INT) {
    IF (value < 0) {
        THROW ValueError("Value must be positive");
    }
    IF (value > 1000) {
        THROW ValueError("Value too large");
    }
    RETURN(value * 2);
}
```

### Safe Type Conversion

```mowlang
FUNCTION INT stringToInt(str: STR) {
    TRY {
        RETURN(INT(str));
    } CATCH (TypeError e) {
        THROW RuntimeException("Cannot convert to integer: " + str);
    }
}
```

### Accumulator Pattern

```mowlang
FUNCTION INT sumList(items: LIST) {
    INT sum = 0;
    FOR (CONST item : items) {
        sum = sum + item;
    }
    RETURN(sum);
}
```

## See Also

- [LANGUAGE.md](LANGUAGE.md) - Complete reference
- [GETTING_STARTED.md](GETTING_STARTED.md) - Introduction
- [CONTROL_FLOW.md](CONTROL_FLOW.md) - Loops and conditionals
- [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - Error handling in functions
- [TYPES.md](TYPES.md) - Type system
