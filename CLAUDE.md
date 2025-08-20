# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

TVScript is a Rust-based implementation of a TradingView PineScript parser and execution environment. It's designed as a multi-crate workspace providing high-performance, type-safe parsing and execution of PineScript code.

## Common Development Commands

### Building and Testing
```bash
# Build all crates in workspace
cargo build

# Build with optimizations
cargo build --release

# Run all tests
cargo test

# Run tests for specific crate
cargo test -p lexer
cargo test -p parser

# Run specific test
cargo test test_name

# Check code without building
cargo check

# Lint code
cargo clippy

# Lint with all targets
cargo clippy --all-targets

# Format code
cargo fmt
```

### Development Workflow
```bash
# Quick development check (fast compilation)
cargo check

# Run tests with output
cargo test -- --nocapture

# Test specific integration test
cargo test --test pratt_parser_tests

# Run tests without failing fast (run all tests)
cargo test --no-fail-fast
```

## Architecture Overview

### Crate Structure
The project follows a modular pipeline architecture:

1. **lexer** - Finite State Machine-based tokenizer
   - Handles all PineScript tokens, operators, literals
   - State machine documented with PlantUML diagrams
   
2. **parser** - Pratt parser for expression parsing  
   - Generates Abstract Syntax Tree (AST)
   - Comprehensive JSON-based test suite
   - Features: constant pool, string slicing, span-based error reporting

3. **memory** - Memory management utilities and abstractions

4. **compiler** - Compilation pipeline (in development)

5. **tvscript** - Main library entry point

6. **test_utils** - Shared testing utilities across crates

### Key Design Patterns

**Finite State Machine Lexer**: Sophisticated state machine handles complex tokenization cases including scientific notation, multi-character operators, and comments.

**Pratt Parser**: Operator precedence parsing with modular parselet design for extensibility. Supports peek-ahead for complex parsing decisions.

**Error Handling**: Consistent error types using `thiserror` with span-based error reporting including source location tracking.

**Memory Management**: Custom address and pointer abstractions preparing for advanced memory management features.

## Test Organization

### Parser Tests
- JSON-driven testing with structured test cases in `crates/parser/tests/pratt_tests.json`
- Schema validation via `pratt_test_schema.json`
- Categories include operator precedence and expression parsing
- Run with: `cargo test --test pratt_parser_tests`

### Lexer Tests  
- Unit tests for tokenization
- State machine transition testing
- Run with: `cargo test -p lexer`

## Grammar Definition

The project includes formal EBNF grammar definition in `tvscript.ebnf` covering:
- Program structure and statements
- Variable declarations and expressions
- Lexical elements (identifiers, numbers, strings)

## Development Status

Currently implementing Phase 1 (Lexer) and Phase 2 (Parser) from the roadmap in `TODO.md`. Recent work includes:
- Unary operators and variable declaration support
- Assignment operator precedence fixes  
- Array and ternary expression parsing
- Member access and function call parsing

## Key Files to Understand

- `crates/lexer/src/lexer.rs` - Main lexer implementation
- `crates/parser/src/pratt.rs` - Pratt parser core logic
- `crates/parser/src/ast.rs` - AST node definitions
- `tvscript.ebnf` - Formal grammar specification
- `TODO.md` - Development roadmap and phases