# mayocc — C compiler in OCaml

## Stack

- **OCaml 5.4+** with **dune** build system
- **Base** (Jane Street) as stdlib replacement
- **Stdio** for I/O
- **ppx_inline_test** for unit tests
- **ocamlformat** (`profile=janestreet`) for formatting

## Project structure

```
lib/    — compiler library (tested here)
bin/    — CLI entry point (thin)
```

## Conventions (following janestreet/base)

### Every source file starts with

```ocaml
open! Base
open! Stdio
```

`open!` (with `!`) suppresses the "ambiguous" warning.

### No polymorphic comparison

`=`, `<>`, `<`, `>`, `<=`, `>=` from the stdlib are **not available**. Use instead:

| Instead of              | Write                          |
|-------------------------|--------------------------------|
| `a = b` (for strings)   | `String.(a = b)`               |
| `compare a b`           | `String.compare a b`           |
| `a = b` (any type)      | `Poly.(a = b)`                 |

### Stdlib access

If you need the original OCaml stdlib, use the `Stdlib` module explicitly:

```ocaml
Stdlib.print_string "hello"
```

Never alias `Stdlib.Foo` — always write `Stdlib.Foo` in full.

## Tests

Write inline tests with `ppx_inline_test`:

```ocaml
let%test "description" = expression
let%test_unit "description" = assert (expression)
```

Run: `dune runtest`

## Formatting

```sh
ocamlformat --inplace lib/**/*.ml bin/**/*.ml
```

Or rely on editor integration.

## Build & run

```sh
dune build
dune exec bin/main.exe
dune runtest
```
