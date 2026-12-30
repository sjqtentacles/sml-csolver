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
      val () = Harness.section "solve stops at the first solution"
      (* 10^20 assignments: finishes only if search stops at the first *)
      val names = List.tabulate (20, fn i => "v" ^ Int.toString i)
      val free = List.foldl (fn (n, p) => C.addVar p n (upto (0, 9))) (C.make ()) names
      val () = Harness.checkIntList "20 free variables are all 0"
                 (List.map (fn _ => 0) names,
                  case C.solve free of SOME a => List.map #2 a | NONE => [])
      val () = Harness.check "solve = head of solveAll, after backtracking"
                 (C.solve (nQueens 6) = SOME (List.hd (C.solveAll (nQueens 6))))

      val () = Harness.section "offsetNeq near the ends of int"
      val top = 2147483647
      val bot = ~2147483647 - 1
      (* does offsetNeq (x, y, k) allow x = a, y = b? *)
      fun allows (a, b, k) =
        Option.isSome (C.solve
          (C.addConstraint
             (C.addVar (C.addVar (C.make ()) "x" [a]) "y" [b])
             (C.offsetNeq ("x", "y", k))))
        handle Overflow => false
      val () = Harness.check "0 <> top + 1" (allows (0, top, 1))
      val () = Harness.check "0 <> bot - 1" (allows (0, bot, ~1))
      val () = Harness.check "bot <> top + top" (allows (bot, top, top))
      val () = Harness.check "top = 0 + top" (not (allows (top, 0, top)))
      val () = Harness.check "top = (top - 1) + 1" (not (allows (top, top - 1, 1)))
      val () = Harness.check "bot = (bot + 1) - 1" (not (allows (bot, bot + 1, ~1)))
      val () = Harness.check "bot = 0 + bot" (not (allows (bot, 0, bot)))
      val () = Harness.check "-1 = top + bot" (not (allows (~1, top, bot)))
      val near = upto (~3, 3)
      val () = Harness.check "agrees with x <> y + k on small values"
                 (List.all (fn a => List.all (fn b => List.all (fn k =>
                    allows (a, b, k) = (a <> b + k)) near) near) near)

      val () = Harness.section "allDifferent counts every permutation"
      (* there are exactly 3! = 6 permutations *)
      val () = Harness.checkInt "6 permutations" (6, List.length (C.solveAll perm))
    in
      ()
    end
end
