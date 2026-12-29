# sml-csolver

[![CI](https://github.com/sjqtentacles/sml-csolver/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-csolver/actions/workflows/ci.yml)

A finite-domain **constraint solver** (CSP) in pure Standard ML — declare
integer-valued variables with finite domains and constraints relating them, and
the solver prunes domains with **AC-3 arc consistency** and then runs a
deterministic **backtracking search** to find satisfying assignments. No FFI,
no external dependencies, and **deterministic**, byte-identically under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

> **This is constraint _satisfaction_, not CSP-processes.** Despite the
> overlapping acronym, `sml-csolver` solves finite-domain Constraint
> Satisfaction Problems (N-queens, Sudoku, map colouring, …). It is *not*
> Hoare's Communicating Sequential Processes — that is a separate project
> (`sml-csp`). Don't confuse the two.

## Status

- 66 assertions, green on MLton and Poly/ML.
- Basis library only; no vendored dependencies, builds standalone.
- Pure and deterministic across compilers: no FFI, no wall-clock, no ambient
  randomness, no threads. The same problem always yields the same solution(s)
  in the same order, byte-identically across runs and compilers.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-csolver
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-csolver/... (via smlpkg)
in
  ...
end
```

This brings `structure CSolver` into scope.

## Quick start

```sml
open CSolver

(* Map colouring: WA, NT, SA, Q with 3 colours; adjacent regions differ. *)
val problem =
  let
    val withVars =
      List.foldl (fn (r, p) => addVar p r [1, 2, 3]) (make ())
        ["WA", "NT", "SA", "Q"]
    val edges = [("WA","NT"),("WA","SA"),("NT","SA"),("NT","Q"),("SA","Q")]
  in
    List.foldl (fn ((a, b), p) => addConstraint p (notEqual (a, b)))
      withVars edges
  end

val one  = solve problem      (* SOME [("NT",2),("Q",1),("SA",3),("WA",1)] *)
val all  = solveAll problem   (* every colouring; here there are 6          *)
val doms = domains problem    (* domains after AC-3, sorted by name         *)
```

N-queens, by way of `allDifferent` plus diagonal disequalities, reproduces the
known solution counts ([OEIS A000170](https://oeis.org/A000170)):

```sml
List.length (solveAll (nQueens 4))   (* 2  *)
List.length (solveAll (nQueens 6))   (* 4  *)
List.length (solveAll (nQueens 8))   (* 92 *)
```

## API (`signature CSOLVER`)

```sml
type problem      (* a CSP under construction (abstract) *)
type constraint   (* a constraint over the variables (abstract) *)

(* build a problem *)
val make          : unit -> problem
val addVar        : problem -> string -> int list -> problem  (* name, domain *)
val addConstraint : problem -> constraint -> problem

(* constraints *)
val allDifferent : string list -> constraint
val binary       : string * string * (int * int -> bool) -> constraint
val equal        : string * string -> constraint           (* x  = y *)
val notEqual     : string * string -> constraint           (* x <> y *)
val lessThan     : string * string -> constraint           (* x  < y *)
val offsetNeq    : string * string * int -> constraint     (* x <> y + k *)

(* solve *)
val solve    : problem -> (string * int) list option   (* one assignment, or NONE *)
val solveAll : problem -> (string * int) list list     (* all assignments         *)
val domains  : problem -> (string * int list) list     (* domains after AC-3      *)
```

### Conventions

- **Variables** are named by `string` and hold an `int`. A domain is a finite
  `int list`; it is stored **de-duplicated and ascending**. Re-adding a name
  **replaces** its domain (last write wins) while keeping its insertion
  position. An empty domain is allowed but makes the problem unsatisfiable.
- **Determinism.** Search assigns variables in **insertion order** and tries
  values in **ascending** order, so `solve` always returns the same assignment
  and `solveAll` enumerates solutions in the same fixed order across runs,
  machines, and compilers.
- Every returned assignment lists its `(name, value)` pairs **sorted by
  variable name**, so a single solution is independent of insertion order.
- `allDifferent names` expands internally to the pairwise `<>` relations
  between the listed variables. Names that are not variables of the problem are
  ignored.
- `binary (x, y, rel)` holds iff `rel (vx, vy)` for the assigned values; the
  arithmetic helpers (`equal`, `notEqual`, `lessThan`, `offsetNeq`) are all
  defined in terms of it.
- `domains p` reports the variables' domains **after AC-3** runs, sorted by
  name. A wiped-out (empty) domain means the problem is already unsatisfiable.

## Algorithm

1. **AC-3 arc consistency.** Each binary relation contributes two directed
   arcs. A value `v` survives in `dom(x)` for an arc `(x, y)` only if some `w`
   in `dom(y)` satisfies the relation. The worklist is processed to a fixpoint,
   re-enqueuing the in-arcs of any variable whose domain shrinks. This prunes
   domains (and can prove unsatisfiability outright) before any search.
2. **Backtracking search.** Variables are assigned in insertion order over the
   AC-3-pruned domains, values ascending. Each tentative assignment is checked
   against every binary relation linking it to an already-assigned variable;
   `solveAll` continues the depth-first enumeration to collect all solutions.

The whole pipeline is pure and side-effect free, which is what makes the
output byte-identical across compilers.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite (**66 assertions**):

- **AC-3 pruning** — `x < y` trims domain endpoints, `x < y < z` chains down to
  singletons, disjoint-domain `x = y` wipes both domains, and `domains` sorts
  and de-duplicates.
- **`solve` validity & shape** — smallest value chosen, assignment sorted by
  name, binary constraints respected, a 4x4 Latin square comes back valid, and
  `allDifferent` over three variables yields exactly `3! = 6` permutations.
- **N-queens solution counts** (A000170) via `solveAll`: `n = 1 -> 1`,
  `2 -> 0`, `3 -> 0`, `4 -> 2`, `5 -> 10`, `6 -> 4`, `7 -> 40`, `8 -> 92`,
  every `n = 8` placement independently verified valid, plus a deterministic
  first `n = 5` solution and a stable `solveAll`.
- **Sudoku** — a 4x4 puzzle (2x2 boxes) with clues is solved, satisfies all
  row/column/box all-different rules, preserves its clues, and has a **unique**
  completion.
- **Over-constrained** problems return `NONE` / `[]`: empty domains, the
  pigeonhole `allDifferent`, contradictory `x = y ∧ x ≠ y`, disjoint-domain
  equality, and unsatisfiable `n = 2, 3` queens.

## Example

`make example` builds three problems and prints deterministic results
(byte-identical under MLton and Poly/ML):

```
=== sml-csolver demo (finite-domain CSP) =====================

Map colouring: WA, NT, SA, Q with 3 colours (adjacent differ)
  solution: {NT=2, Q=1, SA=3, WA=1}
  total colourings: 6

4-queens: AC-3 pruned column domains (rows still possible)
  q0 -> [0, 1, 2, 3]
  q1 -> [0, 1, 2, 3]
  q2 -> [0, 1, 2, 3]
  q3 -> [0, 1, 2, 3]
  first solution (col=row): {q0=1, q1=3, q2=0, q3=2}
  total solutions n=4: 2
  total solutions n=6: 4
  total solutions n=8: 92

4x4 Sudoku (clues: s02=1, s10=2, s21=4, s33=3)
  4 3 1 2
  2 1 3 4
  3 4 2 1
  1 2 4 3
  completions: 1

=============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator can crash on some inputs. See
`.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).
