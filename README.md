# Rat Compiler

A complete compiler for the **Rat** programming language, written in **OCaml**. This project implements a multi-pass compilation pipeline that translates Rat source code into TAM (Teaching Abstract Machine) assembly.

## 📋 Table of Contents

- [Overview](#overview)
- [Language Features](#language-features)
- [Project Architecture](#project-architecture)
- [Compilation Passes](#compilation-passes)
- [Installation](#installation)
- [Usage](#usage)
- [Testing](#testing)
- [Project Structure](#project-structure)
- [Examples](#examples)
- [Contributing](#contributing)

## 🔍 Overview

The Rat compiler is an educational compiler project that demonstrates core compiler construction concepts including:

- Lexical analysis (with **ocamllex**)
- Syntax analysis (with **Menhir** parser generator)
- Semantic analysis (identifier resolution & type checking)
- Memory placement
- Code generation targeting TAM

## 🚀 Language Features

Rat is a statically-typed imperative language supporting:

### Data Types
- **Primitive types**: `bool`, `int`, `rat` (rational numbers)
- **Pointers**: `int*`, `bool*`, etc.
- **Enumerations**: User-defined enumerated types
- **Void**: For procedures

### Expressions
- Arithmetic operations: `+`, `*`
- Rational number literals: `[numerator/denominator]`
- Comparison operators: `=`, `<`
- Pointer operations: `new`, `null`, dereferencing (`*`), address-of (`&`)
- Function calls

### Control Structures
- Conditionals: `if`/`else`
- Loops: `while`
- Functions and procedures with `return`

### Advanced Features
- **Enumerations**: Define custom enumerated types
- **Pointers**: Full pointer support with allocation and dereferencing
- **Pass by Reference**: Use `ref` keyword for reference parameters

## 🏗️ Project Architecture

```
┌─────────────┐    ┌─────────────┐    ┌─────────────┐    ┌─────────────┐    ┌─────────────┐
│   Lexer     │───▶│   Parser    │───▶│  TDS Pass   │───▶│  Type Pass  │───▶│ Placement   │
│ (lexer.mll)│    │(parser.mly) │    │(passeTds)   │    │(passeType)  │    │   Pass      │
└─────────────┘    └─────────────┘    └─────────────┘    └─────────────┘    └─────────────┘
                                                                                    │
                                                                                    ▼
                                                                            ┌─────────────┐
                                                                            │ Code Gen    │
                                                                            │(passeCode)  │
                                                                            └─────────────┘
                                                                                    │
                                                                                    ▼
                                                                            ┌─────────────┐
                                                                            │  TAM Code   │
                                                                            │  (.tam)     │
                                                                            └─────────────┘
```

## 🔄 Compilation Passes

### 1. Lexical Analysis (`lexer.mll`)
Tokenizes the source code, recognizing:
- Keywords: `const`, `print`, `if`, `else`, `while`, `bool`, `int`, `rat`, `void`, `return`, `null`, `new`, `ref`, `enum`
- Operators and delimiters
- Identifiers and literals

### 2. Syntactic Analysis (`parser.mly`)
Parses tokens into an Abstract Syntax Tree (AST) according to the Rat grammar using Menhir.

### 3. Identifier Resolution (`passeTdsRat.ml`)
- Builds the Symbol Table (TDS - Table des Symboles)
- Resolves identifier scopes
- Detects undeclared identifiers and double declarations
- Handles nested scopes (functions, blocks)

### 4. Type Checking (`passeTypeRat.ml`)
- Verifies type consistency
- Resolves operator overloading (`+` for int vs rat)
- Checks function call signatures
- Validates reference parameter usage

### 5. Memory Placement (`passePlacementRat.ml`)
- Assigns memory addresses to variables
- Calculates stack frame layouts
- Handles different memory regions (SB, LB)

### 6. Code Generation (`passeCodeRatToTam.ml`)
- Generates TAM assembly instructions
- Handles function calls and returns
- Implements pointer operations
- Generates labels for control flow

## 📦 Installation

### Prerequisites
- **OCaml** (>= 4.08)
- **Dune** build system (>= 2.8)
- **Menhir** parser generator
- **ppx_inline_test** and **ppx_expect** for testing

### Build

```bash
# Clone the repository
git clone <repository-url>
cd sourceEtu

# Build the project
dune build

# Run tests
dune runtest
```

## 💻 Usage

### Compiling a Rat Program

```bash
# Using dune exec
dune exec -- ocaml -I _build/default/.rat.objs/byte -I ~/.opam/default/lib/ppx_inline_test/runtime-lib rat.cma

# Or compile directly from OCaml toplevel
#use "topfind";;
#require "rat";;
Compilateur.compiler "myprogram.rat";;
```

### Running TAM Code
The compiler generates `.tam` files that can be executed using a TAM interpreter.

## 🧪 Testing

The project includes comprehensive test suites:

```bash
# Run all tests
dune runtest

# Run specific test category
dune runtest tests/type
dune runtest tests/tam
dune runtest tests/gestion_id
dune runtest tests/placement
```

### Test Categories
- **gestion_id/**: Identifier resolution tests
- **type/**: Type checking tests
- **placement/**: Memory placement tests
- **tam/**: Code generation tests
- **combinaison/**: Integration tests with multiple features
- **enumeration/**: Enumeration-specific tests

## 📁 Project Structure

```
sourceEtu/
├── lexer.mll           # Lexical analyzer specification
├── parser.mly          # Grammar specification (Menhir)
├── ast.ml              # Abstract Syntax Tree definitions
├── type.ml             # Type definitions and utilities
├── tds.ml              # Symbol Table (Table des Symboles)
├── exceptions.ml       # Compiler exceptions
├── passe.ml            # Pass interface module
├── passeTdsRat.ml      # Identifier resolution pass
├── passeTypeRat.ml     # Type checking pass
├── passePlacementRat.ml# Memory placement pass
├── passeCodeRatToTam.ml# TAM code generation pass
├── compilateur.ml      # Main compiler module
├── tam.ml              # TAM instruction generation utilities
├── code.ml             # Code output utilities
├── printerAst.ml       # AST pretty printing
├── dune                # Build configuration
├── dune-project        # Dune project settings
└── tests/              # Test suites
    ├── combinaison/    # Integration tests
    ├── enumeration/    # Enum feature tests
    ├── gestion_id/     # Identifier tests
    ├── placement/      # Memory layout tests
    ├── tam/            # Code generation tests
    └── type/           # Type system tests
```

## 📝 Examples

### Hello World (Print an integer)
```rat
main {
  print 42;
}
```

### Variables and Arithmetic
```rat
main {
  int x = 10;
  int y = 5;
  print (x + y);
}
```

### Rational Numbers
```rat
main {
  rat r = [1/2];
  rat s = [1/3];
  print (r + s);
}
```

### Functions
```rat
int add(int a, int b) {
  return (a + b);
}

main {
  int result = add(3, 4);
  print result;
}
```

### Pass by Reference
```rat
void increment(ref int x) {
  x = (x + 1);
  return;
}

main {
  int n = 10;
  increment(ref n);
  print n;  // prints 11
}
```

### Enumerations
```rat
enum Color {Red, Green, Blue};

main {
  Color c = Red;
  if ((c = Red)) {
    print 1;
  } else {
    print 0;
  }
}
```

### Pointers
```rat
main {
  int* p = (new int);
  (*p) = 42;
  print (*p);
}
```

### Complete Example with Multiple Features
```rat
enum Type {Entier, Reel};

void incrementer(ref int x) {
  x = (x + 1);
  return;
}

void traiter(Type t, ref int v) {
  if ((t = Entier)) {
    v = (v * 2);
  } else {
    v = (v + 100);
  }
  return;
}

main {
  Type t = Entier;
  int valeur = 5;
  print valeur;         // 5
  incrementer(ref valeur);
  print valeur;         // 6
  traiter(t, ref valeur);
  print valeur;         // 12
  t = Reel;
  traiter(t, ref valeur);
  print valeur;         // 112
}
```

## 🛠️ Technical Details

### Abstract Syntax Tree Phases
The compiler defines multiple AST variants for different compilation phases:

1. **AstSyntax**: Raw AST from parser
2. **AstTds**: AST with resolved identifiers (info_ast references)
3. **AstType**: AST with type-decorated nodes
4. **AstPlacement**: AST with memory placement information

### Type System
- `Bool`: 1 memory unit
- `Int`: 1 memory unit
- `Rat`: 2 memory units (numerator + denominator)
- `Pointeur`: 1 memory unit (address)
- `Void`: 0 memory units
- `Enum`: 1 memory unit (integer tag)

### Error Handling
The compiler provides detailed error messages for:
- `DoubleDeclaration`: Identifier declared multiple times in same scope
- `IdentifiantNonDeclare`: Reference to undeclared identifier
- `MauvaiseUtilisationIdentifiant`: Incorrect use of identifier type
- `TypeInattendu`: Type mismatch
- `TypesParametresInattendus`: Function parameter type mismatch
- `RefMismatch`: Reference parameter mismatch
- `RetourDansMain`: Return statement in main block
- `RetourManquant`: Missing return in function

## 📄 License

This project is developed for educational purposes as part of a compiler construction course (TDL - Théorie des Langages).

## 🤝 Contributing

1. Fork the repository
2. Create a feature branch (`git checkout -b feature/amazing-feature`)
3. Commit your changes (`git commit -m 'Add amazing feature'`)
4. Push to the branch (`git push origin feature/amazing-feature`)
5. Open a Pull Request

---

**Built with ❤️ using OCaml, Menhir, and Dune**
