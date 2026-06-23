(* test_solve.sml -- solve returns a valid, deterministic assignment, and the
   assignment-shape invariants (sorted by name, one value per variable). *)

structure SolveTests =
struct
  open Support
  structure C = CSolver

  fun run () =
    let
      val () = Harness.section "solve a trivial single-variable problem"
      val p1 = C.addVar (C.make ()) "x" [5, 7, 9]
      val () = Harness.checkBool "has a solution" (true, Option.isSome (C.solve p1))
      val () = (case C.solve p1 of
                  SOME a => Harness.checkInt "smallest value chosen" (5, valueOf (a, "x"))
                | NONE => Harness.check "smallest value chosen" false)

      val () = Harness.section "solution is sorted by variable name"
      val p2 =
        C.addVar (C.addVar (C.addVar (C.make ()) "zeta" [1]) "alpha" [2]) "mu" [3]
      val () = (case C.solve p2 of
                  SOME a => Harness.checkStringList "names ascending"
                              (["alpha", "mu", "zeta"], List.map #1 a)
                | NONE => Harness.check "names ascending" false)

      val () = Harness.section "solve respects binary constraints"
      (* x + 1 = y style relation via binary; with x,y in {1..4} and x<y and
         y<>3, ascending search should yield x=1, y=2. *)
      val p3 =
        C.addConstraint
          (C.addConstraint
             (C.addVar (C.addVar (C.make ()) "x" [1,2,3,4]) "y" [1,2,3,4])
             (C.lessThan ("x", "y")))
          (C.binary ("x", "y", fn (vx, vy) => vy <> 3))
      val () = (case C.solve p3 of
                  SOME a =>
                    ( Harness.checkInt "x = 1" (1, valueOf (a, "x"))
                    ; Harness.checkInt "y = 2" (2, valueOf (a, "y")) )
                | NONE => ( Harness.check "x = 1" false
                          ; Harness.check "y = 2" false ))

      val () = Harness.section "solve a 4x4 Latin square -> valid square"
      val sq = C.solve (latinSquare 4)
      val () = Harness.checkBool "4x4 Latin square solvable" (true, Option.isSome sq)
      val () = (case sq of
                  SOME a =>
                    let
                      val idx = upto (0, 3)
                      fun rowVals r = List.map (fn c => valueOf (a, cellName (r, c))) idx
                      fun colVals c = List.map (fn r => valueOf (a, cellName (r, c))) idx
                      fun distinct xs =
                        List.length xs =
                        List.length (List.foldl (fn (x, acc) =>
                                       if List.exists (fn y => y = x) acc then acc
                                       else x :: acc) [] xs)
                      val rowsOk = List.all (fn r => distinct (rowVals r)) idx
                      val colsOk = List.all (fn c => distinct (colVals c)) idx
                      val inRange =
                        List.all (fn (_, v) => v >= 1 andalso v <= 4) a
                    in
                      Harness.check "rows & cols distinct, values 1..4"
                        (rowsOk andalso colsOk andalso inRange)
                    end
                | NONE => Harness.check "rows & cols distinct, values 1..4" false)

      val () = Harness.section "allDifferent forces a permutation"
      val perm =
        C.addConstraint
          (C.addVar (C.addVar (C.addVar (C.make ()) "a" [1,2,3]) "b" [1,2,3]) "c" [1,2,3])
          (C.allDifferent ["a", "b", "c"])
      val () = (case C.solve perm of
                  SOME a =>
                    Harness.checkIntList "first solution is 1,2,3"
                      ([1, 2, 3], [valueOf (a, "a"), valueOf (a, "b"), valueOf (a, "c")])
                | NONE => Harness.check "first solution is 1,2,3" false)
      (* there are exactly 3! = 6 permutations *)
      val () = Harness.checkInt "6 permutations" (6, List.length (C.solveAll perm))
    in
      ()
    end
end
