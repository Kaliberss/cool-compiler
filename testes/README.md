# Test suite

## Layout

- `errors/<name>.cl` + `<name>.errors` — the `.errors` file holds a single
  integer: the expected number of compiler diagnostics (semantic lines starting
  with `-Linha`/`-Erro`, or parse lines starting with `Erro em Linha`).
- `valid/<name>.cl` + `<name>.expected` — golden stdout, created by hand from
  COOL semantics. Optional `<name>.stdin` is fed to the compiled program.
- `run_tests.sh` — the harness (uses `nix develop` internally for clang/llvm-as).

## Golden provenance

Goldens are hand-authored traces of the programs under the Aiken COOL report:

- attribute initializers run ancestors-first then own, in declaration order;
- `x = e` is a *comparison*, only `x <- e` assigns (this is what
  `testesem.expected` tests);
- `e1 = e2` on non-basic types is pointer identity;
- integer division truncates.

⚠.hs.expected and testesem.expected are hand-traced (initializer side effects
and the famous `init` trap). If they ever fail once real codegen exists,
re-verify the trace before assuming the compiler is wrong.

2026-11-09 re-verification: hs.expected and life.expected were hand-traced
with slips and have been replaced with machine-verified strict-Aiken output
(ancestors-first init order in declaration order, `case` = least matching
branch type). hs: the original trace omitted the `i : Object <- printh()`
initializer prints. life: it omitted the leading `out_string("\n")` of
`CellularAutomaton.print()` in each frame and missed one cell birth at (0,3)
in generation 2. A separate semantic-phase bug (checkMath returned `Add` for
`-`, `*`, `/`) kept `life` grids wrong; it is fixed.

2026-11-12 runtime-abort hardening: five new goldens cover the runtime error
paths. `void_dispatch` ("Dispatch on void."), `void_case` ("Case on void."),
`div_zero` ("Division by zero.") and `case_nomatch` ("Abort called from class
Int") print messages DEFINED BY COOL-COMP (the reference coolc wording differs
slightly); `void_eq` encodes `=` with void: void = void is true, void vs any
object is false, operands are never dereferenced. `cells.expected` is the
classic Aiken-distribution 1D cellular automaton, machine-verified against an
independent ring simulation (generation 0 prints the source literal verbatim,
trailing spaces included; later generations render dead cells as `.`).

These tests exposed two latent codegen bugs, both fixed: the GEP for
`@.tag_names`/`@.new_tbl` stepped whole arrays instead of elements (first
index must be 0, tag goes second), so `type_name`/`abort`/`new SELF_TYPE`
read garbage; and the tag tables were emitted in class-name order but indexed
by tag value (Int printed as "Main").

Note: CoolToJS (https://cooltojs.nathanfriend.com/) can be used as a sanity
reference when debugging, but beware of its quirks: its console appends a
newline per `out_string` call and its integer division follows JS semantics.
