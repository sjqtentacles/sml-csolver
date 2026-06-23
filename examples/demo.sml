(* demo.sml

   A tour of `sml-csolver`: a finite-domain constraint solver. We build a few
   small problems -- map colouring, the 4-queens puzzle, and a 4x4 Sudoku --
   then prune their domains with AC-3 and search for solutions. The output is
   fully deterministic and byte-identical across MLton and Poly/ML: no clocks,
   no randomness.

   NOTE: this is constraint SATISFACTION, not Communicating Sequential
   Processes.

   Build and run with `make example`. *)

structure C = CSolver

fun line s = print (s ^ "\n")

fun upto (lo, hi) = if lo > hi then [] else lo :: upto (lo + 1, hi)

fun showAssign a =
  "{" ^ String.concatWith ", "
          (List.map (fn (n, v) => n ^ "=" ^ Int.toString v) a) ^ "}"

fun showDomains ds =
  String.concatWith "\n"
    (List.map
       (fn (n, d) =>
          "  " ^ n ^ " -> [" ^ String.concatWith ", " (List.map Int.toString d) ^ "]")
       ds)

val () = line "=== sml-csolver demo (finite-domain CSP) ====================="
val () = line ""

(* ---- 1. Map colouring -----------------------------------------------------

   Colour four regions (WA, NT, SA, Q) with 3 colours (1,2,3) so adjacent
   regions differ. SA borders all of the others. *)
val () = line "Map colouring: WA, NT, SA, Q with 3 colours (adjacent differ)"
val mapP =
  let
    val withVars =
      List.foldl (fn (r, p) => C.addVar p r [1, 2, 3]) (C.make ())
        ["WA", "NT", "SA", "Q"]
    val edges = [("WA","NT"),("WA","SA"),("NT","SA"),("NT","Q"),("SA","Q")]
  in
    List.foldl (fn ((a, b), p) => C.addConstraint p (C.notEqual (a, b)))
      withVars edges
  end
val () = (case C.solve mapP of
            SOME a => line ("  solution: " ^ showAssign a)
          | NONE => line "  no solution")
val () = line ("  total colourings: " ^ Int.toString (List.length (C.solveAll mapP)))
val () = line ""

(* ---- 2. 4-queens ----------------------------------------------------------

   One variable per column; value is the row. All rows distinct and no shared
   diagonals. *)
fun queenName i = "q" ^ Int.toString i
fun nQueens n =
  let
    val cols = upto (0, n - 1)
    val withVars =
      List.foldl (fn (i, p) => C.addVar p (queenName i) (upto (0, n - 1)))
        (C.make ()) cols
    val withRows = C.addConstraint withVars (C.allDifferent (List.map queenName cols))
    fun pairs [] = []
      | pairs (x :: xs) = List.map (fn y => (x, y)) xs @ pairs xs
  in
    List.foldl
      (fn ((i, j), p) =>
         let
           val d = j - i
           val p1 = C.addConstraint p (C.offsetNeq (queenName i, queenName j, d))
         in
           C.addConstraint p1 (C.offsetNeq (queenName i, queenName j, ~d))
         end)
      withRows (pairs cols)
  end

val () = line "4-queens: AC-3 pruned column domains (rows still possible)"
val () = line (showDomains (C.domains (nQueens 4)))
val () = (case C.solve (nQueens 4) of
            SOME a => line ("  first solution (col=row): " ^ showAssign a)
          | NONE => line "  no solution")
val () = line ("  total solutions n=4: " ^ Int.toString (List.length (C.solveAll (nQueens 4))))
val () = line ("  total solutions n=6: " ^ Int.toString (List.length (C.solveAll (nQueens 6))))
val () = line ("  total solutions n=8: " ^ Int.toString (List.length (C.solveAll (nQueens 8))))
val () = line ""

(* ---- 3. 4x4 Sudoku --------------------------------------------------------

   Symbols 1..4, four 2x2 boxes, with a few clues fixing cells to singletons. *)
fun cell (r, c) = "s" ^ Int.toString r ^ Int.toString c
val givens = [ (0, 2, 1), (1, 0, 2), (2, 1, 4), (3, 3, 3) ]
fun sudoku4 () =
  let
    val idx = upto (0, 3)
    val cells = List.concat (List.map (fn r => List.map (fn c => (r, c)) idx) idx)
    fun domainOf (r, c) =
      case List.find (fn (gr, gc, _) => gr = r andalso gc = c) givens of
        SOME (_, _, v) => [v]
      | NONE => [1, 2, 3, 4]
    val withVars =
      List.foldl (fn ((r, c), p) => C.addVar p (cell (r, c)) (domainOf (r, c)))
        (C.make ()) cells
    val withRows =
      List.foldl (fn (r, p) => C.addConstraint p
                    (C.allDifferent (List.map (fn c => cell (r, c)) idx)))
        withVars idx
    val withCols =
      List.foldl (fn (c, p) => C.addConstraint p
                    (C.allDifferent (List.map (fn r => cell (r, c)) idx)))
        withRows idx
    val boxes = [(0,0),(0,2),(2,0),(2,2)]
    fun boxCells (br, bc) =
      [ cell (br, bc), cell (br, bc+1), cell (br+1, bc), cell (br+1, bc+1) ]
  in
    List.foldl (fn (b, p) => C.addConstraint p (C.allDifferent (boxCells b)))
      withCols boxes
  end

val () = line "4x4 Sudoku (clues: s02=1, s10=2, s21=4, s33=3)"
val () = (case C.solve (sudoku4 ()) of
            SOME a =>
              let
                fun rowStr r =
                  "  " ^ String.concatWith " "
                    (List.map (fn c => Int.toString (#2 (valOf
                       (List.find (fn (n, _) => n = cell (r, c)) a)))) (upto (0, 3)))
              in
                List.app (fn r => line (rowStr r)) (upto (0, 3))
              end
          | NONE => line "  no solution")
val () = line ("  completions: " ^ Int.toString (List.length (C.solveAll (sudoku4 ()))))
val () = line ""
val () = line "============================================================="
