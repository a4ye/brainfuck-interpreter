# brainfuck-interpreter

A brainfuck interpreter written in OCaml.

## Usage

```
dune exec brainfuck_interpreter <file.bf>
```

## Implementation specs

Standard brainfuck has several underspecified behaviors. This interpreter makes the following choices:

| Behavior | This implementation |
|---|---|
| Memory size | 30,000 cells |
| Cell size | 8-bit unsigned (0–255) |
| Cell overflow | Wraps (255 + 1 = 0, 0 - 1 = 255) |
| Pointer out of bounds | Runtime error |
| EOF on `,` | Cell set to 0 |

## Architecture

The interpreter is structured as three passes:

1. **Tokenizer** (`lib/tokenizer.ml`) — maps source characters to tokens, ignoring all non-operator characters
2. **Parser** (`lib/parser.ml`) — converts the token list into an AST, nesting loop bodies recursively
3. **Interpreter** (`lib/interpreter.ml`) — evaluates the AST against a mutable tape
