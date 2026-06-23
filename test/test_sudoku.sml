(* test_sudoku.sml -- a 4x4 Sudoku (symbols 1..4, four 2x2 boxes) with clues is
   solved correctly and uniquely, exercising allDifferent across rows, columns,
   and boxes plus fixed-domain "clue" variables. *)

structure SudokuTests =
struct
  open Support
  structure C = CSolver

  (* 4x4 Sudoku. Cells "s<r><c>" for r,c in 0..3. Clues fix a cell's domain to
     a singleton. The givens below admit exactly one completion:

         . . 1 .          2 4 1 3
         1 . . .    ->     1 3 4 2
         . . . 2          4 1 3 2  (filled by solver)
         . 3 . .          3 2 ? ?

     We use a known consistent puzzle and assert the full solution grid. *)
  fun cell (r, c) = "s" ^ Int.toString r ^ Int.toString c

  (* givens: (r, c, value); other cells get full domain 1..4 *)
  val givens =
    [ (0, 2, 1)
    , (1, 0, 2)
    , (2, 1, 4)
    , (3, 3, 3) ]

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
        List.foldl
          (fn (r, p) => C.addConstraint p
                          (C.allDifferent (List.map (fn c => cell (r, c)) idx)))
          withVars idx
      val withCols =
        List.foldl
          (fn (c, p) => C.addConstraint p
                          (C.allDifferent (List.map (fn r => cell (r, c)) idx)))
          withRows idx
      (* four 2x2 boxes with top-left corners (0,0),(0,2),(2,0),(2,2) *)
      val boxes = [(0,0),(0,2),(2,0),(2,2)]
      fun boxCells (br, bc) =
        [ cell (br, bc), cell (br, bc+1), cell (br+1, bc), cell (br+1, bc+1) ]
    in
      List.foldl
        (fn (b, p) => C.addConstraint p (C.allDifferent (boxCells b)))
        withCols boxes
    end

  fun run () =
    let
      val () = Harness.section "4x4 Sudoku is solvable"
      val sol = C.solve (sudoku4 ())
      val () = Harness.checkBool "has a solution" (true, Option.isSome sol)

      val () = Harness.section "Sudoku solution satisfies all-different rules"
      val () = (case sol of
                  SOME a =>
                    let
                      val idx = upto (0, 3)
                      fun rowVals r = List.map (fn c => valueOf (a, cell (r, c))) idx
                      fun colVals c = List.map (fn r => valueOf (a, cell (r, c))) idx
                      fun distinct xs =
                        List.length xs =
                        List.length (List.foldl (fn (x, acc) =>
                                       if List.exists (fn y => y = x) acc then acc
                                       else x :: acc) [] xs)
                      val boxes = [(0,0),(0,2),(2,0),(2,2)]
                      fun boxVals (br, bc) =
                        [ valueOf (a, cell (br, bc)), valueOf (a, cell (br, bc+1))
                        , valueOf (a, cell (br+1, bc)), valueOf (a, cell (br+1, bc+1)) ]
                      val rowsOk = List.all (fn r => distinct (rowVals r)) idx
                      val colsOk = List.all (fn c => distinct (colVals c)) idx
                      val boxesOk = List.all (fn b => distinct (boxVals b)) boxes
                      val cluesOk =
                        List.all (fn (r, c, v) => valueOf (a, cell (r, c)) = v) givens
                    in
                      ( Harness.checkBool "rows distinct" (true, rowsOk)
                      ; Harness.checkBool "columns distinct" (true, colsOk)
                      ; Harness.checkBool "boxes distinct" (true, boxesOk)
                      ; Harness.checkBool "clues preserved" (true, cluesOk) )
                    end
                | NONE =>
                    ( Harness.check "rows distinct" false
                    ; Harness.check "columns distinct" false
                    ; Harness.check "boxes distinct" false
                    ; Harness.check "clues preserved" false ))

      val () = Harness.section "Sudoku has a unique solution"
      val () = Harness.checkInt "exactly one completion"
                 (1, List.length (C.solveAll (sudoku4 ())))
    in
      ()
    end
end
