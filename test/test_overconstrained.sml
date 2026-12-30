(* test_overconstrained.sml -- problems that cannot be satisfied return NONE
   from `solve` and `[]` from `solveAll`. *)

structure OverConstrainedTests =
struct
  open Support
  structure C = CSolver

  fun run () =
    let
      val () = Harness.section "empty domain is unsatisfiable"
      val p0 = C.addVar (C.make ()) "x" []
      val () = Harness.checkBool "solve = NONE" (true, not (Option.isSome (C.solve p0)))
      val () = Harness.checkInt "solveAll = []" (0, List.length (C.solveAll p0))

      val () = Harness.section "allDifferent with too few values"
      (* three vars, all-different, but only two distinct values available *)
      val p1 =
        C.addConstraint
          (C.addVar (C.addVar (C.addVar (C.make ()) "a" [1,2]) "b" [1,2]) "c" [1,2])
          (C.allDifferent ["a", "b", "c"])
      val () = Harness.checkBool "pigeonhole solve = NONE"
                 (true, not (Option.isSome (C.solve p1)))
      val () = Harness.checkInt "pigeonhole solveAll = []" (0, List.length (C.solveAll p1))

      val () = Harness.section "contradictory binary constraints"
      (* x = y and x <> y at once *)
      val p2 =
        C.addConstraint
          (C.addConstraint
             (C.addVar (C.addVar (C.make ()) "x" [1,2,3]) "y" [1,2,3])
             (C.equal ("x", "y")))
          (C.notEqual ("x", "y"))
      val () = Harness.checkBool "x=y & x<>y solve = NONE"
                 (true, not (Option.isSome (C.solve p2)))
      val () = Harness.checkInt "x=y & x<>y solveAll = []" (0, List.length (C.solveAll p2))

      val () = Harness.section "disjoint-domain equality"
      val p3 =
        C.addConstraint
          (C.addVar (C.addVar (C.make ()) "x" [1,2]) "y" [3,4])
          (C.equal ("x", "y"))
      val () = Harness.checkBool "disjoint solve = NONE"
                 (true, not (Option.isSome (C.solve p3)))

      val () = Harness.section "relations from a variable to itself"
      val x12 = C.addVar (C.make ()) "x" [1, 2]
      val () = Harness.check "x <> x has no solution"
                 (C.solveAll (C.addConstraint x12 (C.notEqual ("x", "x"))) = [])
      val () = Harness.check "x = x changes nothing"
                 (C.solveAll (C.addConstraint x12 (C.equal ("x", "x")))
                  = [[("x", 1)], [("x", 2)]])
      val only2 = C.addConstraint x12 (C.binary ("x", "x", fn (a, b) => a + b = 4))
      val () = Harness.check "x + x = 4 leaves x = 2"
                 (C.solve only2 = SOME [("x", 2)])
      val () = Harness.check "domains shows it" (C.domains only2 = [("x", [2])])
      val () = Harness.check "and it propagates to neighbours"
                 (C.domains (C.addConstraint (C.addVar only2 "y" [1, 2, 3])
                               (C.lessThan ("x", "y")))
                  = [("x", [2]), ("y", [3])])
      val () = Harness.check "repeated name in allDifferent has no solution"
                 (C.solveAll (C.addConstraint (C.addVar (C.addVar (C.make ()) "a" [1, 2]) "b" [1, 2])
                                (C.allDifferent ["a", "a", "b"])) = [])
      val () = Harness.check "repeated unknown name is still ignored"
                 (List.length (C.solveAll (C.addConstraint x12
                                (C.allDifferent ["x", "z", "z"]))) = 2)

      val () = Harness.section "n-queens n=2 and n=3 are unsatisfiable"
      val () = Harness.checkInt "n=2 -> []" (0, List.length (C.solveAll (nQueens 2)))
      val () = Harness.checkInt "n=3 -> []" (0, List.length (C.solveAll (nQueens 3)))
      val () = Harness.checkBool "n=3 solve = NONE"
                 (true, not (Option.isSome (C.solve (nQueens 3))))
    in
      ()
    end
end
