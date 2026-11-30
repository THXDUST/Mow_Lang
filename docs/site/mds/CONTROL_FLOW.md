# Control Flow in MowLang

Detailed guide to loops, conditionals, and program flow control.

## Table of Contents

1. [Conditionals](#conditionals)
2. [Loops](#loops)
3. [Loop Control](#loop-control)
4. [Labels and Goto](#labels-and-goto)

## Conditionals

### If Statement

Execute code based on a condition.

```mowlang
IF (age >= 18) {
    PRINTL("You are an adult");
}
```

**Conditions must evaluate to BOOL:**

```mowlang
BOOL canVote = (age >= 18);
IF (canVote) {
    PRINTL("You can vote");
}
```

### If-Else

Provide alternative path when condition is false.

```mowlang
IF (temperature > 30) {
    PRINTL("It's hot!");
} ELSE {
    PRINTL("It's comfortable");
}
```

### If-Elseif-Else

Chain multiple conditions.

```mowlang
IF (score >= 90) {
    PRINTL("Grade: A");
} ELSEIF (score >= 80) {
    PRINTL("Grade: B");
} ELSEIF (score >= 70) {
    PRINTL("Grade: C");
} ELSE {
    PRINTL("Grade: F");
}
```

### Complex Conditions

Combine conditions with logical operators:

```mowlang
// AND
IF (age >= 18 && hasLicense) {
    PRINTL("Can drive");
}

// OR
IF (isWeekend || isHoliday) {
    PRINTL("Day off");
}

// NOT
IF (!(isRaining)) {
    PRINTL("Go outside");
}
```

## Loops

### While Loop

Repeat code while condition is true.

```mowlang
INT count = 0;
WHILE (count < 5) {
    PRINTL("Count: " + count);
    count = count + 1;
}

// Output:
// Count: 0
// Count: 1
// Count: 2
// Count: 3
// Count: 4
```

### For Loop

Loop with initialization, condition, and update.

```mowlang
FOR (INT i = 0; i < 5; i = i + 1) {
    PRINTL("Iteration: " + i);
}
```

**Structure:**
```
FOR (init; condition; update) {
    body
}
```

1. `init` - Initialize loop variable
2. `condition` - Check before each iteration
3. `update` - Run after each iteration
4. `body` - Code to repeat

**Examples:**

```mowlang
// Count up by 1
FOR (INT i = 0; i < 10; i = i + 1) {
    PRINTL(i);
}

// Count up by 2
FOR (INT i = 0; i < 10; i = i + 2) {
    PRINTL(i);  // 0, 2, 4, 6, 8
}

// Count down
FOR (INT i = 10; i > 0; i = i - 1) {
    PRINTL(i);  // 10, 9, 8, ..., 1
}

// Nested loops
FOR (INT i = 0; i < 3; i = i + 1) {
    FOR (INT j = 0; j < 3; j = j + 1) {
        PRINTL(i + ", " + j);
    }
}
```

### For-Each Loop (Iterate over List)

Loop through list elements:

```mowlang
LIST numbers = [10, 20, 30, 40];
FOR (CONST item : numbers) {
    PRINTL("Item: " + item);
}

// Output:
// Item: 10
// Item: 20
// Item: 30
// Item: 40
```

**With expressions in list:**

```mowlang
FOR (CONST num : [1, 2, 3, 4, 5]) {
    PRINTL(num * 2);  // 2, 4, 6, 8, 10
}
```

### For-Each Loop (Iterate over Dictionary)

Loop through key-value pairs:

```mowlang
DICT persons = {"name": "Alice", "age": 30, "city": "NYC"};
FOR (CONST key, CONST value : persons) {
    PRINTL(key + " => " + value);
}

// Output:
// name => Alice
// age => 30
// city => NYC
```

## Loop Control

### Break Statement

Exit a loop early.

```mowlang
FOR (INT i = 0; i < 10; i = i + 1) {
    IF (i == 5) {
        BREAK;  // Exit loop
    }
    PRINTL(i);  // 0, 1, 2, 3, 4
}
```

### Continue Statement

Skip to the next iteration.

```mowlang
FOR (INT i = 0; i < 5; i = i + 1) {
    IF (i == 2) {
        CONTINUE;  // Skip this iteration
    }
    PRINTL(i);  // 0, 1, 3, 4
}
```

### Break in While Loop

```mowlang
INT counter = 0;
WHILE (TRUE) {  // Infinite loop
    PRINTL(counter);
    counter = counter + 1;
    IF (counter >= 5) {
        BREAK;  // Exit when counter reaches 5
    }
}
```

### Continue in While Loop

```mowlang
INT i = 0;
WHILE (i < 5) {
    i = i + 1;
    IF (i == 3) {
        CONTINUE;  // Skip printing 3
    }
    PRINTL(i);  // 1, 2, 4, 5
}
```

## Labels and Goto

### Creating Labels

Mark a location in code with a label:

```mowlang
LABEL("start");
PRINTL("Starting");
```

### Goto Statement

Jump to a labeled location:

```mowlang
LABEL("loop");
PRINTL("In loop");
INT x = READ("Continue? (1=yes, 0=no): ");
IF (x == 1) {
    GOTO("loop");  // Jump back to label
}
PRINTL("Done");
```

### Practical Example: Retry Logic

```mowlang
LABEL("retry");
INT age = READ("Enter age: ");
IF (age < 0 || age > 150) {
    PRINTL("Invalid age, try again");
    GOTO("retry");
}
PRINTL("Age accepted: " + age);
```

## Control Flow Patterns

### Pattern: Process Until Valid

```mowlang
LABEL("input_loop");
STR input = READ("Enter yes or no: ");
IF (input != "yes" && input != "no") {
    PRINTL("Invalid input");
    GOTO("input_loop");
}
PRINTL("You entered: " + input);
```

### Pattern: Counted Retries

```mowlang
INT attempts = 0;
LABEL("attempt");
attempts = attempts + 1;
STR password = READ("Enter password: ");
IF (password != "secret") {
    IF (attempts < 3) {
        PRINTL("Wrong! Try again (" + (3 - attempts) + " left)");
        GOTO("attempt");
    } ELSE {
        PRINTL("Too many attempts!");
        EXIT(1);
    }
}
PRINTL("Access granted!");
```

### Pattern: Skip Items in Loop

```mowlang
FOR (INT i = 1; i <= 10; i = i + 1) {
    IF (i == 5 || i == 7) {
        CONTINUE;  // Skip 5 and 7
    }
    PRINTL(i);
}
```

### Pattern: Nested Loop Exit

```mowlang
LABEL("outer_loop");
FOR (INT i = 0; i < 3; i = i + 1) {
    FOR (INT j = 0; j < 3; j = j + 1) {
        IF (i == 1 && j == 1) {
            GOTO("done");  // Exit nested loops
        }
        PRINTL(i + ", " + j);
    }
}
LABEL("done");
PRINTL("Finished");
```

## Best Practices

1. **Use while for unknown iterations** - When you don't know loop count
2. **Use for for known iterations** - When you know the count
3. **Use for-each for collections** - Cleaner syntax for lists/dicts
4. **Prefer break/continue over goto** - More readable in loops
5. **Avoid deep nesting** - Makes code hard to read
6. **Clear loop conditions** - Make intent obvious

## Common Errors

```mowlang
// ❌ Infinite loop (forgot to update counter)
WHILE (i < 10) {
    PRINTL(i);
    // Missing: i = i + 1
}

// ✅ Correct version
WHILE (i < 10) {
    PRINTL(i);
    i = i + 1;  // Update counter
}

// ❌ Break outside loop
BREAK;  // ERROR!

// ✅ Break inside loop
WHILE (TRUE) {
    IF (condition) {
        BREAK;  // Valid
    }
}
```

## See Also

- [LANGUAGE.md](LANGUAGE.md) - Complete reference
- [GETTING_STARTED.md](GETTING_STARTED.md) - Introduction
- [FUNCTIONS.md](FUNCTIONS.md) - Function control flow
- [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - Exception flow
