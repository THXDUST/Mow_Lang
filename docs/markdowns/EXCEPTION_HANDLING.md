# Exception Handling in MowLang

Complete guide to error handling with try-catch-finally-throw.

## Table of Contents

1. [Overview](#overview)
2. [Try-Catch Blocks](#try-catch-blocks)
3. [Exception Types](#exception-types)
4. [Throwing Exceptions](#throwing-exceptions)
5. [Finally Blocks](#finally-blocks)
6. [Exception Propagation](#exception-propagation)
7. [Practical Examples](#practical-examples)

## Overview

MowLang provides comprehensive exception handling to manage errors gracefully:

- **TRY** - Code that might fail
- **CATCH** - Handle specific exceptions
- **FINALLY** - Cleanup code (always runs)
- **THROW** - Raise custom exceptions

This allows robust error handling for user input, type conversions, and runtime errors.

## Try-Catch Blocks

### Basic Try-Catch

```mowlang
TRY {
    INT age = READ("Enter age: ");
    PRINTL("You are " + age + " years old");
} CATCH (TypeError e) {
    PRINTL("Invalid input - please enter a number");
}
```

### Catching Specific Exception Types

Each CATCH block handles a specific exception type:

```mowlang
TRY {
    INT value = INT(READ("Number: "));
} CATCH (TypeError e) {
    PRINTL("TypeError: " + e);
}
```

### Multiple CATCH Blocks

Handle different exception types:

```mowlang
TRY {
    // Code that might fail
} CATCH (TypeError e) {
    PRINTL("Type error: " + e);
} CATCH (NameError e) {
    PRINTL("Name error: " + e);
} CATCH (RuntimeError e) {
    PRINTL("Runtime error: " + e);
}
```

### Generic Exception Handler

Catch any exception with `Exception`:

```mowlang
TRY {
    // Risky code
} CATCH (Exception e) {
    PRINTL("Something went wrong: " + e);
}
```

**Exception Type Hierarchy:**
The generic `Exception` catches all exception types:
- TypeError
- NameError
- RuntimeError
- ValueError
- SyntaxError
- KeyboardInterruptError

## Exception Types

### TypeError

Occurs when type conversion fails:

```mowlang
TRY {
    INT age = "not_a_number";  // TypeError
} CATCH (TypeError e) {
    PRINTL("Cannot convert string to INT: " + e);
}
```

### NameError

Occurs when a variable or function doesn't exist:

```mowlang
TRY {
    PRINTL(undefined_variable);  // NameError
} CATCH (NameError e) {
    PRINTL("Variable not found: " + e);
}
```

### RuntimeError

General runtime errors:

```mowlang
TRY {
    // Some runtime operation fails
    THROW RuntimeError("Something broke");
} CATCH (RuntimeError e) {
    PRINTL("Runtime error: " + e);
}
```

### ValueError

Invalid value error:

```mowlang
TRY {
    THROW ValueError("Invalid value provided");
} CATCH (ValueError e) {
    PRINTL("Value error: " + e);
}
```

### SyntaxError

Code syntax is incorrect:

```mowlang
TRY {
    // Syntax errors usually caught at parse time
    THROW SyntaxError("Invalid syntax");
} CATCH (SyntaxError e) {
    PRINTL("Syntax error: " + e);
}
```

### KeyboardInterruptError

User pressed Ctrl+C:

```mowlang
TRY {
    WHILE (TRUE) {
        PRINTL("Running...");
    }
} CATCH (KeyboardInterruptError e) {
    PRINTL("Program interrupted by user");
}
```

## Throwing Exceptions

### Throw RuntimeException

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

TRY {
    INT age = validateAge(-5);
} CATCH (RuntimeException e) {
    PRINTL("Invalid age: " + e);
}
```

### Throw ValueError

```mowlang
FUNCTION INT parseInt(str: STR) {
    IF (str == "") {
        THROW ValueError("Empty string cannot be converted");
    }
    RETURN(INT(str));
}
```

### Throw Custom Errors

```mowlang
FUNCTION VOID processPayment(amount: FLOAT) {
    IF (amount <= 0) {
        THROW RuntimeException("Amount must be positive");
    }
    IF (amount > 10000) {
        THROW RuntimeException("Amount exceeds limit");
    }
    PRINTL("Processing payment: " + amount);
}
```

## Finally Blocks

### Always Executes

The FINALLY block runs regardless of success or exception:

```mowlang
TRY {
    PRINTL("Try block");
} FINALLY {
    PRINTL("Finally block - always runs");
}

// Output:
// Try block
// Finally block - always runs
```

### Cleanup Code

Use FINALLY for cleanup (file closing, resource release, etc.):

```mowlang
TRY {
    INT data = READ("Data: ");
    PRINTL("Processing: " + data);
} CATCH (TypeError e) {
    PRINTL("Invalid input");
} FINALLY {
    PRINTL("Cleanup complete");
}
```

### Finally After Exception

FINALLY executes even if exception occurs:

```mowlang
INT counter = 0;
TRY {
    counter = counter + 1;
    PRINTL("In try: " + counter);
    THROW RuntimeException("Error!");
} CATCH (RuntimeException e) {
    counter = counter + 1;
    PRINTL("In catch: " + counter);
} FINALLY {
    counter = counter + 1;
    PRINTL("In finally: " + counter);
}

// Output:
// In try: 1
// In catch: 2
// In finally: 3
```

## Exception Propagation

### Through Function Calls

Exceptions propagate up the call stack:

```mowlang
FUNCTION INT divideByTwo(x: INT) {
    IF (x == 0) {
        THROW RuntimeException("Zero not allowed");
    }
    RETURN(x / 2);
}

FUNCTION INT process(value: INT) {
    INT result = divideByTwo(value);  // Exception propagates up
    RETURN(result * 2);
}

TRY {
    INT output = process(0);
} CATCH (RuntimeException e) {
    PRINTL("Error caught: " + e);
}
```

### Catching in Different Scopes

```mowlang
// Catch at function level
FUNCTION INT safeDivide(a: INT, b: INT) {
    TRY {
        RETURN(a / b);
    } CATCH (RuntimeException e) {
        RETURN(0);
    }
}

// Or catch at caller level
TRY {
    INT result = divideNumbers(10, 0);
} CATCH (RuntimeException e) {
    PRINTL("Caller caught: " + e);
}
```

## Practical Examples

### Safe Input Reading

```mowlang
FUNCTION INT readIntWithDefault(prompt: STR, default: INT) {
    TRY {
        INT value = READ(prompt);
        RETURN(value);
    } CATCH (TypeError e) {
        PRINTL("Invalid input, using default: " + default);
        RETURN(default);
    }
}

INT age = readIntWithDefault("Age: ", 0);
PRINTL("Age is " + age);
```

### Retry Logic

```mowlang
FUNCTION INT readWithRetry(prompt: STR, maxRetries: INT) {
    INT attempts = 0;
    WHILE (attempts < maxRetries) {
        TRY {
            INT value = READ(prompt);
            PRINTL("Success!");
            RETURN(value);
        } CATCH (TypeError e) {
            attempts = attempts + 1;
            PRINTL("Attempt " + attempts + " failed. Try again.");
        }
    }
    THROW RuntimeException("Max retries exceeded");
}

TRY {
    INT value = readWithRetry("Enter number: ", 3);
} CATCH (RuntimeException e) {
    PRINTL("Failed: " + e);
}
```

### Safe Type Conversion

```mowlang
FUNCTION INT stringToInt(str: STR) {
    TRY {
        INT result = INT(str);
        RETURN(result);
    } CATCH (TypeError e) {
        THROW RuntimeException("Cannot convert '" + str + "' to INT");
    }
}

TRY {
    INT num = stringToInt(READ("Number: "));
} CATCH (RuntimeException e) {
    PRINTL("Conversion failed: " + e);
}
```

### Validation Pattern

```mowlang
FUNCTION INT validateRange(value: INT, min: INT, max: INT) {
    IF (value < min) {
        THROW ValueError("Value too small (min: " + min + ")");
    }
    IF (value > max) {
        THROW ValueError("Value too large (max: " + max + ")");
    }
    RETURN(value);
}

TRY {
    INT score = INT(READ("Score (0-100): "));
    INT validated = validateRange(score, 0, 100);
    PRINTL("Score accepted: " + validated);
} CATCH (TypeError e) {
    PRINTL("Please enter a number");
} CATCH (ValueError e) {
    PRINTL("Invalid range: " + e);
}
```

### Resource Cleanup Pattern

```mowlang
FUNCTION VOID processData(filename: STR) {
    PRINTL("Opening: " + filename);
    
    TRY {
        PRINTL("Reading data...");
        // Simulate reading
        INT value = 100;
        PRINTL("Value: " + value);
    } CATCH (Exception e) {
        PRINTL("Error during read: " + e);
    } FINALLY {
        PRINTL("Closing: " + filename);
        // Cleanup always happens
    }
}

processData("data.txt");
```

## Best Practices

1. **Catch Specific Exceptions First**
   ```mowlang
   TRY {
       INT x = READ("Number: ");
   } CATCH (TypeError e) {
       // Handle type errors first
       PRINTL("Invalid number");
   } CATCH (Exception e) {
       // Generic catch-all last
       PRINTL("Unknown error");
   }
   ```

2. **Provide Context in Error Messages**
   ```mowlang
   CATCH (TypeError e) {
       PRINTL("Cannot convert age: " + e);
   }
   ```

3. **Use FINALLY for Cleanup**
   ```mowlang
   TRY {
       // Main logic
   } FINALLY {
       PRINTL("Cleanup here");
   }
   ```

4. **Don't Ignore Exceptions**
   ```mowlang
   // ❌ Bad - ignores error
   TRY {
       INT x = READ("Number: ");
   } CATCH (TypeError e) {
       // Do nothing
   }
   
   // ✅ Good - handles error
   TRY {
       INT x = READ("Number: ");
   } CATCH (TypeError e) {
       PRINTL("Please enter a valid number");
   }
   ```

5. **Throw Meaningful Exceptions**
   ```mowlang
   // ✅ Good - clear message
   THROW RuntimeException("Age must be positive");
   
   // ❌ Bad - vague message
   THROW RuntimeException("Error");
   ```

## See Also

- [LANGUAGE.md](LANGUAGE.md) - Complete reference
- [GETTING_STARTED.md](GETTING_STARTED.md) - Introduction
- [FUNCTIONS.md](FUNCTIONS.md) - Functions and exceptions
- [TYPES.md](TYPES.md) - Type system and conversions
