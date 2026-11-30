# Documentation Navigation Guide

Visual guide to help you find the information you need.

## Documentation Structure

```
┌─────────────────────────────────────────┐
│           README.md (Overview)          │
│   Quick start, features, keywords       │
└─────────┬───────────────────────────────┘
          │
    ┌─────┴──────────────────────────────────────────────┐
    │                                                      │
    ▼                                                      ▼
┌──────────────────┐                          ┌──────────────────┐
│ GETTING_STARTED  │                          │  LANGUAGE.md     │
│ (New users)      │                          │ (Complete ref)   │
└──────┬───────────┘                          └──────────────────┘
       │                                              │
       │  ┌──────────────┬─────────────┬────────────┘
       │  │              │             │
       ▼  ▼              ▼             ▼
    ┌──────────┐   ┌────────────┐  ┌──────────────┐
    │TYPES.md  │   │FUNCTIONS.md│  │CONTROL_FLOW  │
    │(Data)    │   │(Methods)   │  │(Loops/If)    │
    └──────────┘   └────────────┘  └──────────────┘
       
       ┌─────────────────────────────────┐
       │                                 │
       ▼                                 ▼
   ┌──────────────────────┐      ┌──────────────────┐
   │EXCEPTION_HANDLING.md │      │  IMPORTS.md      │
   │(Try-Catch-Finally)   │      │(Modules, MATH)   │
   └──────────────────────┘      └──────────────────┘

       ┌─────────────────────────────────┐
       │                                 │
       ▼                                 ▼
   ┌──────────────────────┐      ┌──────────────────┐
   │   EXAMPLES.md        │      │  Code samples    │
   │ (Real code)          │      │  & patterns      │
   └──────────────────────┘      └──────────────────┘
```

## Quick Navigation

### I'm new to MowLang
1. Start with [GETTING_STARTED.md](GETTING_STARTED.md)
2. Try examples from [EXAMPLES.md](EXAMPLES.md)
3. Go deeper with [LANGUAGE.md](LANGUAGE.md)

### I want to learn about...

| Topic | Document | Section |
|-------|----------|---------|
| Basic syntax | [GETTING_STARTED.md](GETTING_STARTED.md) | All |
| Variables | [TYPES.md](TYPES.md) | All |
| If/Else/Loops | [CONTROL_FLOW.md](CONTROL_FLOW.md) | All |
| Functions | [FUNCTIONS.md](FUNCTIONS.md) | All |
| Classes | [LANGUAGE.md](LANGUAGE.md) | Classes and OOP |
| Exceptions | [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) | All |
| MATH module | [IMPORTS.md](IMPORTS.md) | MATH Module |
| Custom modules | [IMPORTS.md](IMPORTS.md) | Custom Modules |

### I want to see code

Go to [EXAMPLES.md](EXAMPLES.md) with sections for:
- Hello World
- Variables and Types
- Control Flow
- Functions
- Classes
- Exception Handling
- Data Structures
- Advanced Examples

## Search Tips

### By Feature

**Control Flow:**
- [CONTROL_FLOW.md](CONTROL_FLOW.md) - if/else, for, while, break, continue

**Functions:**
- [FUNCTIONS.md](FUNCTIONS.md) - defining and calling functions

**Data Types:**
- [TYPES.md](TYPES.md) - INT, FLOAT, STR, BOOL, LIST, DICT

**Error Handling:**
- [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - try-catch-finally-throw

**Modules:**
- [IMPORTS.md](IMPORTS.md) - MATH module, custom imports

### By Problem

| Problem | Solution |
|---------|----------|
| "I don't know where to start" | [GETTING_STARTED.md](GETTING_STARTED.md) |
| "How do I read user input?" | [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md#safe-input-reading) + [EXAMPLES.md](EXAMPLES.md#exception-handling) |
| "How do I use functions?" | [FUNCTIONS.md](FUNCTIONS.md) |
| "How do loops work?" | [CONTROL_FLOW.md](CONTROL_FLOW.md#loops) |
| "What types exist?" | [TYPES.md](TYPES.md) |
| "How do exceptions work?" | [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) |
| "How do I import modules?" | [IMPORTS.md](IMPORTS.md) |
| "Show me complete examples" | [EXAMPLES.md](EXAMPLES.md) |

## Document Relationships

### GETTING_STARTED.md
- **Leads to:** All other documents
- **Best for:** First-time users
- **Contains:** Simple examples, basic concepts

### LANGUAGE.md
- **References:** All other guides
- **Best for:** Complete reference
- **Contains:** All features, syntax, keywords

### TYPES.md
- **References:** LANGUAGE.md, EXCEPTION_HANDLING.md
- **Best for:** Type system understanding
- **Contains:** Type definitions, conversions, operations

### FUNCTIONS.md
- **References:** TYPES.md, CONTROL_FLOW.md, EXCEPTION_HANDLING.md
- **Best for:** Function details
- **Contains:** Parameters, return values, recursion

### CONTROL_FLOW.md
- **References:** LANGUAGE.md, FUNCTIONS.md
- **Best for:** Loop and conditional details
- **Contains:** If-else, for, while, break, continue

### EXCEPTION_HANDLING.md
- **References:** TYPES.md, FUNCTIONS.md, EXAMPLES.md
- **Best for:** Error handling strategy
- **Contains:** Try-catch-finally patterns, error types

### IMPORTS.md
- **References:** LANGUAGE.md, EXAMPLES.md
- **Best for:** Module usage
- **Contains:** MATH module, custom modules

### EXAMPLES.md
- **References:** All other documents
- **Best for:** Learning by doing
- **Contains:** Runnable code samples

## Using the Documentation

### Reading a Guide

Each guide is designed to be:
1. **Self-contained** - You can understand the topic without reading others
2. **Cross-referenced** - Links to related topics
3. **Example-rich** - Code samples throughout
4. **Searchable** - Organized with clear headings

### Following Links

When you see a link like [CONTROL_FLOW.md](CONTROL_FLOW.md), you can:
- Click it to go to that document
- See related topics at the bottom of the page
- Return to navigation with the "See Also" section

### Finding What You Need

1. Check the table of contents at the top of each document
2. Use Ctrl+F to search within a document
3. Follow the cross-references at the bottom
4. Ask questions in code comments

## Tips for Effective Learning

1. **Start Simple** - Begin with [GETTING_STARTED.md](GETTING_STARTED.md)
2. **Try Examples** - Run code from [EXAMPLES.md](EXAMPLES.md)
3. **Understand Topics Deeply** - Read the specific guide (FUNCTIONS, TYPES, etc.)
4. **Practice Patterns** - Use EXCEPTION_HANDLING.md patterns in your code
5. **Reference as Needed** - Use [LANGUAGE.md](LANGUAGE.md) as a quick lookup

## Common Learning Paths

### Path 1: Complete Beginner
1. [GETTING_STARTED.md](GETTING_STARTED.md) - Learn basics
2. [TYPES.md](TYPES.md) - Understand variables
3. [CONTROL_FLOW.md](CONTROL_FLOW.md) - Learn loops/conditionals
4. [FUNCTIONS.md](FUNCTIONS.md) - Write reusable code
5. [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - Handle errors
6. [EXAMPLES.md](EXAMPLES.md) - See real code
7. [LANGUAGE.md](LANGUAGE.md) - Full reference

### Path 2: Experienced Developer
1. [LANGUAGE.md](LANGUAGE.md) - Scan complete reference
2. [EXCEPTION_HANDLING.md](EXCEPTION_HANDLING.md) - Check error handling
3. [IMPORTS.md](IMPORTS.md) - Learn modules
4. [EXAMPLES.md](EXAMPLES.md) - See patterns
5. Use others as needed

### Path 3: Problem Solver
1. Read documentation heading
2. Find specific topic you need
3. Look at examples
4. Try in your code
5. Reference [LANGUAGE.md](LANGUAGE.md) if confused

## Document Maintenance

All documentation is maintained to be:
- **Accurate** - Matches current language version
- **Complete** - Covers all major features
- **Clear** - Easy to understand
- **Updated** - Changes reflected in all docs

---

**Happy learning!** 🎉

Start with [GETTING_STARTED.md](GETTING_STARTED.md) or jump to a specific topic above.
