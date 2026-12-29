(* csolver.sig

   A finite-domain constraint solver (CSP) in pure Standard ML. A *problem* is
   a set of integer-valued variables, each named by a string and equipped with
   a finite integer domain, together with a set of *constraints* relating those
   variables. The solver prunes domains with AC-3 arc consistency and then
   performs a backtracking search to find assignments that satisfy every
   constraint.

   NOTE: this is a finite-domain CSP solver -- constraint SATISFACTION -- and
   is NOT Communicating Sequential Processes. See the separate `sml-csp`
   project for the latter.

   Everything is built on Basis-library `int`/`string` values threaded through
   pure helpers, so the solver is deterministic and behaves identically under
   MLton and Poly/ML. There is no FFI, no wall-clock, no ambient randomness,
   and no threads: the same problem always produces the same solution(s) in the
   same order.

   Determinism
   -----------
     - Variables are searched in the order they were added (insertion order),
       with values tried in ascending numeric order.
     - Every returned assignment lists its `(name, value)` pairs sorted by
       variable name, so a single solution is order-independent.
     - `solveAll` enumerates solutions in a fixed order determined by the
       insertion order of the variables and ascending values, so the list of
       solutions is identical across runs and compilers. *)

signature CSOLVER =
sig
  (* A constraint-satisfaction problem under construction. Abstract: build it
     with `make`, `addVar`, and `addConstraint`. *)
  type problem

  (* A constraint over the problem's variables. Abstract: build it with the
     constructor functions below, then attach it with `addConstraint`. *)
  type constraint

  (* The empty problem: no variables and no constraints. *)
  val make : unit -> problem

  (* `addVar p name domain` returns `p` extended with a variable `name` whose
     finite domain is the (de-duplicated, ascending) set of integers in
     `domain`. Re-adding an existing name replaces its domain (last write
     wins). An empty domain is permitted but makes the problem unsatisfiable. *)
  val addVar : problem -> string -> int list -> problem

  (* `addConstraint p c` returns `p` with constraint `c` attached. *)
  val addConstraint : problem -> constraint -> problem

  (* `allDifferent names` constrains every listed variable to take a distinct
     value. Names that are not variables of the problem are ignored. A
     variable listed twice cannot differ from itself, so it has no solution. *)
  val allDifferent : string list -> constraint

  (* `binary (x, y, rel)` constrains variables `x` and `y` so that
     `rel (vx, vy)` holds for their assigned values `vx`, `vy`. If `x` and `y`
     are the same variable, `rel (vx, vx)` must hold. *)
  val binary : string * string * (int * int -> bool) -> constraint

  (* Arithmetic convenience constructors, all defined in terms of `binary`. *)
  val equal     : string * string -> constraint   (* x  = y *)
  val notEqual  : string * string -> constraint   (* x <> y *)
  val lessThan  : string * string -> constraint   (* x  < y *)
  val offsetNeq : string * string * int -> constraint
    (* `offsetNeq (x, y, k)` holds iff vx <> vy + k. Useful for diagonals. *)

  (* `solve p` returns one satisfying assignment as a list of `(name, value)`
     pairs sorted by variable name, or `NONE` if the problem is unsatisfiable.
     The assignment is fully deterministic. *)
  val solve : problem -> (string * int) list option

  (* `solveAll p` returns every satisfying assignment, each sorted by variable
     name, in a deterministic order. An unsatisfiable problem yields `[]`. *)
  val solveAll : problem -> (string * int) list list

  (* `domains p` returns the problem's variables with their current domains,
     sorted by variable name, after applying AC-3 arc consistency. Exposed so
     that callers can observe domain pruning. A wiped-out (empty) domain means
     the problem is already unsatisfiable. *)
  val domains : problem -> (string * int list) list
end
