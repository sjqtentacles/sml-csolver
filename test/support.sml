(* support.sml -- shared helpers for the sml-csolver tests.

   CSP answers are exact integer assignments, so comparisons use the harness's
   structural `checkInt`/`checkIntList` rather than any epsilon: there is no
   floating point anywhere in this library. The helpers here build the standard
   problem instances (N-queens, a Latin square) that several suites reuse and
   provide predicates for independently validating a returned assignment. *)

structure Support =
struct
  structure C = CSolver

  fun upto (lo, hi) = if lo > hi then [] else lo :: upto (lo + 1, hi)

  (* Look up a variable's value in a sorted (name, value) assignment. *)
  fun valueOf (assign : (string * int) list, name) =
    case List.find (fn (k, _) => k = name) assign of
      SOME (_, v) => v
    | NONE => raise Fail ("no value for " ^ name)

  (* ---- N-queens as a CSP ----

     One variable per column "q0".."q(n-1)"; the value is the row (0..n-1) of
     the queen in that column. Constraints: all rows distinct (no two queens
     share a row), and no two queens share a diagonal: for columns i < j,
     |row i - row j| <> j - i, encoded as the pair of offset disequalities
     row i <> row j + (j - i) and row i <> row j - (j - i). *)
  fun queenName i = "q" ^ Int.toString i

  fun nQueens n =
    let
      val cols = upto (0, n - 1)
      val withVars =
        List.foldl (fn (i, p) => C.addVar p (queenName i) (upto (0, n - 1)))
          (C.make ()) cols
      val withRows = C.addConstraint withVars (C.allDifferent (List.map queenName cols))
      (* add diagonal constraints for every pair i < j *)
      fun pairs [] = []
        | pairs (x :: xs) = List.map (fn y => (x, y)) xs @ pairs xs
      val diagonals = pairs cols
    in
      List.foldl
        (fn ((i, j), p) =>
           let
             val d = j - i
             val p1 = C.addConstraint p (C.offsetNeq (queenName i, queenName j, d))
           in
             C.addConstraint p1 (C.offsetNeq (queenName i, queenName j, ~d))
           end)
        withRows
        diagonals
    end

  (* Independently verify a solution to the n-queens problem. *)
  fun queensOk (n, assign) =
    let
      val cols = upto (0, n - 1)
      val rows = List.map (fn i => valueOf (assign, queenName i)) cols
      fun pairs [] = []
        | pairs (x :: xs) = List.map (fn y => (x, y)) xs @ pairs xs
      val colPairs = pairs cols
      fun rowAt i = valueOf (assign, queenName i)
      fun absI x = if x < 0 then ~x else x
      val rowsDistinct =
        List.all (fn (i, j) => rowAt i <> rowAt j) colPairs
      val diagsOk =
        List.all (fn (i, j) => absI (rowAt i - rowAt j) <> absI (i - j)) colPairs
      val inDomain = List.all (fn r => r >= 0 andalso r < n) rows
    in
      List.length assign = n andalso inDomain andalso rowsDistinct andalso diagsOk
    end

  (* ---- Latin square (order n) ----

     n*n cells "c<r>_<col>", each with domain 1..n. Every row's cells differ;
     every column's cells differ. A solved Latin square has each symbol once
     per row and once per column. *)
  fun cellName (r, c) = "c" ^ Int.toString r ^ "_" ^ Int.toString c

  fun latinSquare n =
    let
      val idx = upto (0, n - 1)
      val cells = List.concat (List.map (fn r => List.map (fn c => (r, c)) idx) idx)
      val withVars =
        List.foldl (fn ((r, c), p) => C.addVar p (cellName (r, c)) (upto (1, n)))
          (C.make ()) cells
      val withRows =
        List.foldl
          (fn (r, p) => C.addConstraint p
                          (C.allDifferent (List.map (fn c => cellName (r, c)) idx)))
          withVars idx
    in
      List.foldl
        (fn (c, p) => C.addConstraint p
                        (C.allDifferent (List.map (fn r => cellName (r, c)) idx)))
        withRows idx
    end
end
