# Examples - Code Samples

Practical examples demonstrating MowLang features.

## Table of Contents

1. [Hello World](#hello-world)
2. [Variables and Types](#variables-and-types)
3. [Control Flow](#control-flow)
4. [Functions](#functions)
5. [Classes and Objects](#classes-and-objects)
6. [Exception Handling](#exception-handling)
7. [Data Structures](#data-structures)
8. [Advanced Examples](#advanced-examples)

## Hello World

```mowlang
PRINTL("Hello, World!");
```

Run with:
```powershell
python src/mowlang.py hello.mow
```

## Variables and Types

### Basic Variable Declaration

```mowlang
// Integer
INT age = 25;
PRINTL("Age: " + age);

// Float
FLOAT height = 1.80;
PRINTL("Height: " + height);

// String
STR name = "Alice";
PRINTL("Name: " + name);

// Boolean
BOOL isStudent = TRUE;
PRINTL("Student: " + isStudent);

// Constants
CONST INT MAX_USERS = 100;
PRINTL("Max Users: " + MAX_USERS);
```

### Type Conversion

```mowlang
// String to INT
STR numStr = "42";
INT num = INT(numStr);
PRINTL("Number: " + num);

// INT to String
INT value = 100;
STR text = STR(value);
PRINTL("Text: " + text);

// Safe conversion with error handling
TRY {
    INT age = INT(READ("Age: "));
    PRINTL("You are " + age + " years old");
} CATCH (TypeError e) {
    PRINTL("Invalid input");
}
```

## Control Flow

### If-Else Example

```mowlang
INT score = 75;

IF (score >= 90) {
    PRINTL("Grade: A");
} ELSE IF (score >= 80) {
    PRINTL("Grade: B");
} ELSE IF (score >= 70) {
    PRINTL("Grade: C");
} ELSE {
    PRINTL("Grade: F");
}
```

### For Loop Example

```mowlang
// Countdown
FOR (INT i = 10; i > 0; i = i - 1) {
    PRINTL(i);
}
PRINTL("Blastoff!");

// Times table
INT number = 7;
FOR (INT i = 1; i <= 10; i = i + 1) {
    PRINTL(number + " x " + i + " = " + (number * i));
}
```

### While Loop Example

```mowlang
INT count = 0;
WHILE (count < 5) {
    PRINTL("Iteration: " + count);
    count = count + 1;
}
```

### Looping Through Collections

```mowlang
// Loop through list
LIST numbers = [10, 20, 30, 40, 50];
FOR (CONST num : numbers) {
    PRINTL("Number: " + num);
}

// Loop through dictionary
DICT person = {"name": "Bob", "age": 30, "city": "NYC"};
FOR (CONST key, CONST value : person) {
    PRINTL(key + " => " + value);
}
```

## Functions

### Simple Calculator

```mowlang
FUNCTION INT add(a: INT, b: INT) {
    RETURN(a + b);
}

FUNCTION INT subtract(a: INT, b: INT) {
    RETURN(a - b);
}

FUNCTION INT multiply(a: INT, b: INT) {
    RETURN(a * b);
}

FUNCTION FLOAT divide(a: FLOAT, b: FLOAT) {
    IF (b == 0.0) {
        THROW RuntimeException("Division by zero");
    }
    RETURN(a / b);
}

// Test functions
PRINTL("5 + 3 = " + add(5, 3));
PRINTL("5 - 3 = " + subtract(5, 3));
PRINTL("5 * 3 = " + multiply(5, 3));

TRY {
    FLOAT result = divide(10.0, 2.0);
    PRINTL("10 / 2 = " + result);
} CATCH (RuntimeException e) {
    PRINTL("Error: " + e);
}
```

### Fibonacci Sequence

```mowlang
FUNCTION INT fibonacci(n: INT) {
    IF (n <= 1) {
        RETURN(n);
    }
    RETURN(fibonacci(n - 1) + fibonacci(n - 2));
}

PRINTL("Fibonacci sequence:");
FOR (INT i = 0; i < 10; i = i + 1) {
    PRINTL("Fib(" + i + ") = " + fibonacci(i));
}
```

### Factorial

```mowlang
FUNCTION INT factorial(n: INT) {
    IF (n <= 1) {
        RETURN(1);
    }
    RETURN(n * factorial(n - 1));
}

PRINTL("5! = " + factorial(5));    // 120
PRINTL("10! = " + factorial(10));  // 3628800
```

## Classes and Objects

### Person Class

```mowlang
CLASS Person {
    STR name;
    INT age;
    STR city;
    
    FUNCTION VOID introduce() {
        PRINTL("Hello, I'm " + this.name + " from " + this.city);
    }
    
    FUNCTION VOID haveBirthday() {
        this.age = this.age + 1;
        PRINTL(this.name + " is now " + this.age + " years old");
    }
    
    FUNCTION BOOL isAdult() {
        RETURN(this.age >= 18);
    }
}

// Create and use instances
Person alice;
alice.name = "Alice";
alice.age = 30;
alice.city = "New York";
alice.introduce();

Person bob;
bob.name = "Bob";
bob.age = 16;
bob.city = "Los Angeles";
bob.introduce();
bob.haveBirthday();

IF (alice.isAdult()) {
    PRINTL(alice.name + " is an adult");
}

IF (!bob.isAdult()) {
    PRINTL(bob.name + " is not yet an adult");
}
```

### Bank Account

```mowlang
CLASS BankAccount {
    STR owner;
    FLOAT balance;
    
    FUNCTION VOID deposit(amount: FLOAT) {
        IF (amount <= 0.0) {
            THROW ValueError("Deposit amount must be positive");
        }
        this.balance = this.balance + amount;
        PRINTL(amount + " deposited. New balance: " + this.balance);
    }
    
    FUNCTION VOID withdraw(amount: FLOAT) {
        IF (amount <= 0.0) {
            THROW ValueError("Withdrawal amount must be positive");
        }
        IF (amount > this.balance) {
            THROW RuntimeException("Insufficient funds");
        }
        this.balance = this.balance - amount;
        PRINTL(amount + " withdrawn. New balance: " + this.balance);
    }
    
    FUNCTION FLOAT getBalance() {
        RETURN(this.balance);
    }
    
    FUNCTION VOID printStatement() {
        PRINTL("Account owner: " + this.owner);
        PRINTL("Balance: " + this.balance);
    }
}

// Create account
BankAccount myAccount;
myAccount.owner = "John";
myAccount.balance = 1000.0;
myAccount.printStatement();

TRY {
    myAccount.deposit(500.0);
    myAccount.withdraw(200.0);
    myAccount.printStatement();
} CATCH (Exception e) {
    PRINTL("Error: " + e);
}
```

## Exception Handling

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

INT age = readIntWithDefault("Enter age: ", 18);
PRINTL("Age: " + age);
```

### Validation with Exceptions

```mowlang
FUNCTION INT validateScore(score: INT) {
    IF (score < 0 || score > 100) {
        THROW ValueError("Score must be between 0 and 100");
    }
    RETURN(score);
}

TRY {
    INT score = INT(READ("Enter score (0-100): "));
    INT validated = validateScore(score);
    PRINTL("Score accepted: " + validated);
} CATCH (TypeError e) {
    PRINTL("Please enter a number");
} CATCH (ValueError e) {
    PRINTL("Invalid score: " + e);
} CATCH (Exception e) {
    PRINTL("Error: " + e);
}
```

### Try-Catch-Finally Example

```mowlang
FUNCTION VOID processFile() {
    PRINTL("Opening file...");
    INT counter = 0;
    
    TRY {
        counter = counter + 1;
        PRINTL("Reading file (attempt " + counter + ")");
        
        IF (counter < 3) {
            THROW RuntimeException("File read error");
        }
        
        PRINTL("File processed successfully");
    } CATCH (RuntimeException e) {
        counter = counter + 1;
        PRINTL("Caught error: " + e);
    } FINALLY {
        counter = counter + 1;
        PRINTL("Closing file (total operations: " + counter + ")");
    }
}

processFile();
```

## Data Structures

### Working with Lists

```mowlang
// Create list
LIST scores = [85, 92, 78, 95, 88];

// Find sum
FLOAT sum = 0.0;
FOR (CONST score : scores) {
    sum = sum + FLOAT(score);
}
FLOAT average = sum / FLOAT(LEN(scores));
PRINTL("Average score: " + average);

// Find max
INT max = scores[0];
FOR (INT i = 1; i < LEN(scores); i = i + 1) {
    IF (scores[i] > max) {
        max = scores[i];
    }
}
PRINTL("Max score: " + max);
```

### Working with Dictionaries

```mowlang
// Create dictionary
DICT inventory = {
    "apples": 10,
    "oranges": 15,
    "bananas": 8,
    "grapes": 20
};

// Display inventory
PRINTL("Inventory:");
FOR (CONST item, CONST quantity : inventory) {
    PRINTL("  " + item + ": " + quantity);
}

// Update values
inventory["apples"] = inventory["apples"] - 3;
PRINTL("Apples after sale: " + inventory["apples"]);
```

## Advanced Examples

### Temperature Converter

```mowlang
FUNCTION FLOAT celsiusToFahrenheit(celsius: FLOAT) {
    RETURN(celsius * 9.0 / 5.0 + 32.0);
}

FUNCTION FLOAT fahrenheitToCelsius(fahrenheit: FLOAT) {
    RETURN((fahrenheit - 32.0) * 5.0 / 9.0);
}

FLOAT tempC = 20.0;
FLOAT tempF = celsiusToFahrenheit(tempC);
PRINTL(tempC + "°C = " + tempF + "°F");

FLOAT tempF2 = 68.0;
FLOAT tempC2 = fahrenheitToCelsius(tempF2);
PRINTL(tempF2 + "°F = " + tempC2 + "°C");
```

### Prime Number Checker

```mowlang
FUNCTION BOOL isPrime(n: INT) {
    IF (n < 2) {
        RETURN(FALSE);
    }
    FOR (INT i = 2; i * i <= n; i = i + 1) {
        IF (n % i == 0) {
            RETURN(FALSE);
        }
    }
    RETURN(TRUE);
}

PRINTL("Prime numbers from 1 to 20:");
FOR (INT i = 1; i <= 20; i = i + 1) {
    IF (isPrime(i)) {
        PRINTL(i);
    }
}
```

### Sorting Example

```mowlang
FUNCTION VOID bubbleSort(arr: LIST) {
    INT n = LEN(arr);
    FOR (INT i = 0; i < n; i = i + 1) {
        FOR (INT j = 0; j < n - 1; j = j + 1) {
            IF (arr[j] > arr[j + 1]) {
                // Swap
                INT temp = arr[j];
                arr[j] = arr[j + 1];
                arr[j + 1] = temp;
            }
        }
    }
}

LIST numbers = [64, 34, 25, 12, 22, 11, 90];
PRINTL("Before sort:");
FOR (CONST num : numbers) {
    PRINTL(num);
}

bubbleSort(numbers);
PRINTL("After sort:");
FOR (CONST num : numbers) {
    PRINTL(num);
}
```

### Using Math Module

```mowlang
IMPORT("MATH");

FLOAT radius = 5.0;
FLOAT pi = 3.14159;

// Circle area
FLOAT area = pi * radius * radius;
PRINTL("Circle area: " + area);

// Circle circumference
FLOAT circumference = 2.0 * pi * radius;
PRINTL("Circle circumference: " + circumference);

// Pythagorean theorem
FLOAT a = 3.0;
FLOAT b = 4.0;
FLOAT c = MATH.SQRT(a * a + b * b);
PRINTL("Hypotenuse: " + c);
```

## See Also

- [GETTING_STARTED.md](GETTING_STARTED.md) - Getting started guide
- [LANGUAGE.md](LANGUAGE.md) - Language reference
- [FUNCTIONS.md](FUNCTIONS.md) - Functions guide
- [CONTROL_FLOW.md](CONTROL_FLOW.md) - Control flow guide
- [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - Exception handling
