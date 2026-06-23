(* test_ac3.sml -- AC-3 arc-consistency domain pruning.

   `domains` returns the variables' domains after AC-3 runs, sorted by name, so
   we can assert exactly which values survive arc consistency before any
   search. *)

structure Ac3Tests =
struct
  open Support
  structure C = CSolver

  fun run () =
    let
      val () = Harness.section "AC-3 leaves consistent domains untouched"
      (* x, y in {1,2,3}; constraint x < y. AC-3 should remove the value 3 from
         x (no larger y) and the value 1 from y (no smaller x). *)
      val p =
        C.addConstraint
          (C.addVar (C.addVar (C.make ()) "x" [1, 2, 3]) "y" [1, 2, 3])
          (C.lessThan ("x", "y"))
      val ds = C.domains p
      val () = Harness.checkIntList "x pruned to [1,2]"
                 ([1, 2], valOf (Option.map (fn (_, d) => d)
                                   (List.find (fn (n, _) => n = "x") ds)))
      val () = Harness.checkIntList "y pruned to [2,3]"
                 ([2, 3], valOf (Option.map (fn (_, d) => d)
                                   (List.find (fn (n, _) => n = "y") ds)))

      val () = Harness.section "AC-3 chain propagation"
      (* x < y < z over {1,2,3}: x must be 1, z must be 3, y must be 2. *)
      val q =
        C.addConstraint
          (C.addConstraint
             (C.addVar (C.addVar (C.addVar (C.make ()) "x" [1,2,3]) "y" [1,2,3]) "z" [1,2,3])
             (C.lessThan ("x", "y")))
          (C.lessThan ("y", "z"))
      val qds = C.domains q
      fun dom n = valOf (Option.map (fn (_, d) => d) (List.find (fn (k, _) => k = n) qds))
      val () = Harness.checkIntList "x -> [1]" ([1], dom "x")
      val () = Harness.checkIntList "y -> [2]" ([2], dom "y")
      val () = Harness.checkIntList "z -> [3]" ([3], dom "z")

      val () = Harness.section "AC-3 detects emptiness"
      (* x = y but disjoint domains: AC-3 wipes both domains. *)
      val r =
        C.addConstraint
          (C.addVar (C.addVar (C.make ()) "x" [1, 2]) "y" [3, 4])
          (C.equal ("x", "y"))
      val rds = C.domains r
      fun rdom n = valOf (Option.map (fn (_, d) => d) (List.find (fn (k, _) => k = n) rds))
      val () = Harness.checkIntList "x wiped to []" ([], rdom "x")
      val () = Harness.checkIntList "y wiped to []" ([], rdom "y")

      val () = Harness.section "domains de-duplicates and sorts input"
      val s = C.addVar (C.make ()) "v" [3, 1, 2, 1, 3]
      val sds = C.domains s
      val () = Harness.checkIntList "domain sorted, distinct"
                 ([1, 2, 3], valOf (Option.map (fn (_, d) => d)
                                      (List.find (fn (n, _) => n = "v") sds)))

      val () = Harness.section "domains sorted by variable name"
      val t =
        C.addVar (C.addVar (C.addVar (C.make ()) "beta" [1]) "alpha" [1]) "gamma" [1]
      val () = Harness.checkStringList "names ascending"
                 (["alpha", "beta", "gamma"], List.map #1 (C.domains t))
    in
      ()
    end
end
