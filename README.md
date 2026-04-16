# Lambda Calculus Interpreter

A simple and optimized lambda calculus interpreter implemented in Racket.

## Features

- **Lexer & Parser**: Uses `parser-tools/lex` and `parser-tools/yacc`.
- **Compilation Optimization**: AST is compiled into Racket procedures to improve execution speed by avoiding repeated AST traversal.
- **Global Environment**: Supports variable bindings and global state.
- **REPL**: Interactive Read-Eval-Print Loop for testing lambda expressions.

## Project Structure

- `src/ast.rkt`: AST node definitions and structures.
- `src/lexer.rkt`: Lexical analyzer.
- `src/parser.rkt`: Syntactic analyzer and parser.
- `src/evaluator.rkt`: The core evaluator and compiler that transforms AST into Racket procedures.
- `src/utils.rkt`: Utility functions (e.g., AST to string conversion).
- `src/lambda.rkt`: Main module aggregating all functionalities.
- `src/repl.rkt`: REPL entry point.
- `tests/`: Unit tests.

## Installation

Ensure you have Racket installed:

```bash
sudo apt-get update && sudo apt-get install -y racket
```

Install the project dependencies from the repository root:

```bash
raco pkg install --auto
```

## Usage

### Running the REPL

```bash
./src/repl.rkt
```

### Running Tests

```bash
racket tests/test_interpreter.rkt
```

### Example

```lambda
TRUE = \x.\y. x;
FALSE = \x.\y. y;
IF = \p. p;
? IF TRUE FALSE TRUE;
```

## Compilation Optimization

Every lambda expression is compiled into a Racket procedure `(lambda (env) ...)`. When a closure is called, its `compiled-body` is executed with the current environment, avoiding the need to re-interpret the AST nodes.
