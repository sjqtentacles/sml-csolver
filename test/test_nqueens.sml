(* test_nqueens.sml -- N-queens solution COUNTS via solveAll match the known
   sequence (OEIS A000170): n=4 -> 2, n=5 -> 10, n=6 -> 4, n=8 -> 92. Also
   checks that every returned assignment is an independently-valid placement
   and that solveAll's output is deterministic (stable across two calls). *)

structure NQueensTests =
struct
  open Support
  structure C = CSolver

  fun run () =
    let
      val () = Harness.section "n-queens solution counts (A000170)"
      val () = Harness.checkInt "n=1 -> 1" (1, List.length (C.solveAll (nQueens 1)))
      (* n=2 and n=3 have no solutions *)
      val () = Harness.checkInt "n=2 -> 0" (0, List.length (C.solveAll (nQueens 2)))
      val () = Harness.checkInt "n=3 -> 0" (0, List.length (C.solveAll (nQueens 3)))
      val () = Harness.checkInt "n=4 -> 2" (2, List.length (C.solveAll (nQueens 4)))
      val () = Harness.checkInt "n=5 -> 10" (10, List.length (C.solveAll (nQueens 5)))
      val () = Harness.checkInt "n=6 -> 4" (4, List.length (C.solveAll (nQueens 6)))
      val () = Harness.checkInt "n=7 -> 40" (40, List.length (C.solveAll (nQueens 7)))
      val () = Harness.checkInt "n=8 -> 92" (92, List.length (C.solveAll (nQueens 8)))

      val () = Harness.section "every n=8 solution is a valid placement"
      val sols8 = C.solveAll (nQueens 8)
      val () = Harness.checkBool "all 92 placements valid"
                 (true, List.all (fn a => queensOk (8, a)) sols8)

      val () = Harness.section "solve finds one valid placement"
      val () = (case C.solve (nQueens 6) of
                  SOME a => Harness.checkBool "n=6 single solution valid" (true, queensOk (6, a))
                | NONE => Harness.check "n=6 single solution valid" false)
      val () = Harness.checkBool "n=8 has a solution"
                 (true, Option.isSome (C.solve (nQueens 8)))
      val () = Harness.checkBool "n=3 has no solution"
                 (true, not (Option.isSome (C.solve (nQueens 3))))

      val () = Harness.section "solveAll is deterministic"
      val a1 = C.solveAll (nQueens 5)
      val a2 = C.solveAll (nQueens 5)
      val () = Harness.checkBool "two solveAll calls identical" (true, a1 = a2)
      (* the first n=5 solution under insertion-order/ascending search is
         q0=0,q1=2,q2=4,q3=1,q4=3 *)
      val () = (case C.solve (nQueens 5) of
                  SOME a =>
                    Harness.checkIntList "deterministic first n=5 solution"
                      ([0, 2, 4, 1, 3],
                       [ valueOf (a, "q0"), valueOf (a, "q1"), valueOf (a, "q2")
                       , valueOf (a, "q3"), valueOf (a, "q4") ])
                | NONE => Harness.check "deterministic first n=5 solution" false)
    in
      ()
    end
end
