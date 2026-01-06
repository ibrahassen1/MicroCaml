# MicroCaml Interpreter

A statically scoped interpreter for **MicroCaml**, a simplified OCaml-like functional language.  
This project implements lexical analysis, parsing, and evaluation of expressions with correct runtime semantics.

The interpreter was built as part of a programming languages course and mirrors core concepts used in real-world language interpreters, including environments, closures, and modular compiler design.

---

## Features

- Lexer and parser that convert source code into an abstract syntax tree (AST)
- Expression evaluation with arithmetic, boolean logic, conditionals, and functions
- Proper static scoping with environment-based variable binding
- Modular architecture separating parsing, evaluation, and utility logic
- Test suite to validate interpreter correctness

---

## Project Structure

microcaml-interpreter/
src/ # Core interpreter implementation (.ml / .mli)
bin/ # Executable entry points
test/ # Unit and integration tests
dune-project
dune


Key modules:
- `lexer.ml / lexer.mli` — lexical analysis
- `parser.ml / parser.mli` — syntax parsing
- `eval.ml / eval.mli` — expression evaluation
- `types.ml` — type definitions
- `utils.ml` — shared helper functions

---
## Build and Run

### Prerequisites
- OCaml
- Dune

### Build
```bash
dune build

## Run Test
dune runtest
