(* csolver.sml

   Implementation of `CSOLVER` as a pure, opaque `CSolver` structure: a
   finite-domain constraint-satisfaction solver using AC-3 arc consistency for
   domain pruning followed by a deterministic backtracking search.

   NOTE: this is a finite-domain CSP solver -- constraint SATISFACTION -- and
   is NOT Communicating Sequential Processes (`sml-csp`).

   The whole thing is Basis-library `int`/`string` values threaded through pure
   helpers, so results are deterministic and identical under MLton and Poly/ML.
   There is no FFI, no wall-clock, no randomness, and no mutable state.

   Representation
   --------------
   A `problem` keeps two ordered things for determinism:

     - `vars`: variables in *insertion order*, each paired with its domain (an
       ascending, duplicate-free `int list`). Re-adding a name replaces its
       domain in place (last write wins), preserving position.

     - `constraints`: the attached constraints in insertion order.

   A `constraint` is, internally, just a list of *binary* relations between
   named variables. A `binary (x, y, rel)` constraint is a single relation;
   `allDifferent [a,b,c]` expands to the pairwise `<>` relations between the
   distinct pairs. This uniform binary representation is exactly what AC-3
   consumes, and it keeps the search's consistency check simple.

   AC-3 then enforces arc consistency: a value v survives in dom(x) for an arc
   (x, y, rel) only if some w in dom(y) makes rel(v, w) (in the correct
   orientation) true. Each binary relation contributes two directed arcs. We
   process a worklist of arcs to a fixpoint, re-queuing the neighbours of any
   variable whose domain shrinks. Backtracking search then assigns variables in
   insertion order, values ascending, checking every binary relation that
   touches two already-assigned variables. *)

structure CSolver :> CSOLVER =
struct
  (* A directed/undirected binary relation between two named variables. We
     store the relation as a function on the ordered pair (value-of-x,
     value-of-y). *)
  type relation = { x : string, y : string, rel : int * int -> bool }

  (* A constraint is a bundle of binary relations. *)
  type constraint = relation list

  type problem =
    { vars : (string * int list) list      (* insertion order; domains sorted *)
    , cons : relation list }                (* insertion order                 *)

  (* ---- ordered-int-list set helpers (ascending, duplicate-free) ---- *)

  fun insertInt (x, []) = [x]
    | insertInt (x, y :: ys) =
        if x < y then x :: y :: ys
        else if x = y then y :: ys
        else y :: insertInt (x, ys)

  fun sortDistinct xs = List.foldr (fn (x, acc) => insertInt (x, acc)) [] xs

  fun member (x, xs) = List.exists (fn y => y = x) xs

  (* ---- building problems ---- *)

  fun make () : problem = { vars = [], cons = [] }

  fun addVar ({ vars, cons } : problem) name domain : problem =
    let
      val dom = sortDistinct domain
      val existing = List.exists (fn (n, _) => n = name) vars
      val vars' =
        if existing then
          List.map (fn (n, d) => if n = name then (n, dom) else (n, d)) vars
        else
          vars @ [(name, dom)]
    in
      { vars = vars', cons = cons }
    end

  fun addConstraint ({ vars, cons } : problem) (c : constraint) : problem =
    { vars = vars, cons = cons @ c }

  (* ---- constraint constructors ---- *)

  fun binary (x, y, rel) : constraint = [{ x = x, y = y, rel = rel }]

  fun equal (x, y) = binary (x, y, fn (a, b) => a = b)
  fun notEqual (x, y) = binary (x, y, fn (a, b) => a <> b)
  fun lessThan (x, y) = binary (x, y, fn (a, b) => a < b)

  (* a <> b + k, without computing a sum or difference that may not fit in an
     int: operands of opposite sign are safe to add, of equal sign to subtract. *)
  fun offsetNeq (x, y, k) =
    binary (x, y, fn (a, b) =>
      if (a >= 0) = (k >= 0) then a - k <> b
      else (b >= 0) = (k >= 0) orelse a <> b + k)

  (* allDifferent: pairwise <> over the distinct unordered pairs. *)
  fun allDifferent names : constraint =
    let
      fun pairs [] = []
        | pairs (n :: rest) =
            List.map (fn m => { x = n, y = m, rel = fn (a, b) => a <> b }) rest
            @ pairs rest
    in
      pairs names
    end

  (* ---- domain table (mutable-free, association list keyed by name) ---- *)

  fun lookup (tbl : (string * int list) list, name) =
    case List.find (fn (n, _) => n = name) tbl of
      SOME (_, d) => d
    | NONE => []

  fun update (tbl, name, d) =
    List.map (fn (n, old) => if n = name then (n, d) else (n, old)) tbl

  (* Is `name` actually a variable of the problem? Relations naming unknown
     variables are ignored (the signature says so for allDifferent). *)
  fun known (tbl, name) = List.exists (fn (n, _) => n = name) tbl

  (* ---- AC-3 ----

     Arcs: each relation {x, y, rel} yields two directed arcs. The forward arc
     prunes dom(x): keep v in dom(x) iff exists w in dom(y) with rel(v, w). The
     reverse arc prunes dom(y): keep w in dom(y) iff exists v in dom(x) with
     rel(v, w). We represent an arc by the variable whose domain may shrink
     (`from`), the other variable (`other`), and a `holds : int * int -> bool`
     oriented so `holds (valFrom, valOther)`. *)

  type arc = { from : string, other : string, holds : int * int -> bool }

  fun arcsOf (r : relation) : arc list =
    let val { x, y, rel } = r in
      [ { from = x, other = y, holds = fn (vx, vy) => rel (vx, vy) }
      , { from = y, other = x, holds = fn (vy, vx) => rel (vx, vy) } ]
    end

  (* Revise dom(from) against dom(other) for one arc. Returns (changed, dom'). *)
  fun revise (tbl, { from, other, holds }) =
    let
      val domFrom = lookup (tbl, from)
      val domOther = lookup (tbl, other)
      fun supported v = List.exists (fn w => holds (v, w)) domOther
      val kept = List.filter supported domFrom
    in
      (List.length kept <> List.length domFrom, kept)
    end

  (* All arcs whose `from` is `v` and whose `other` is some specific neighbour,
     used to re-enqueue work when dom(v) shrinks: we must re-check arcs pointing
     *into* v, i.e. arcs with other = v. *)
  fun ac3 (tbl : (string * int list) list, cons : relation list) =
    let
      (* keep only relations whose both endpoints are known variables *)
      val rels = List.filter (fn { x, y, ... } => known (tbl, x) andalso known (tbl, y)) cons
      (* A relation from a variable to itself restricts single values: rel (v, v)
         must hold. Arcs cannot express that, so filter the domain up front. *)
      val (selfRels, pairRels) = List.partition (fn { x, y, ... } => x = y) rels
      val tbl =
        List.foldl
          (fn ({ x, rel, ... }, tbl) =>
             update (tbl, x, List.filter (fn v => rel (v, v)) (lookup (tbl, x))))
          tbl selfRels
      val allArcs = List.concat (List.map arcsOf pairRels)
      fun loop (tbl, []) = tbl
        | loop (tbl, (a : arc) :: rest) =
            let
              val (changed, dom') = revise (tbl, a)
            in
              if not changed then loop (tbl, rest)
              else
                let
                  val tbl' = update (tbl, #from a, dom')
                  (* re-enqueue arcs (z -> from) for neighbours z, since dom(from)
                     shrank and may now fail to support z's values. *)
                  val readd =
                    List.filter (fn (b : arc) => #other b = #from a andalso #from b <> #from a)
                      allArcs
                in
                  loop (tbl', rest @ readd)
                end
            end
    in
      loop (tbl, allArcs)
    end

  (* ---- public domain inspection ---- *)

  fun sortByName (tbl : (string * 'a) list) =
    let
      fun ins (p, []) = [p]
        | ins ((n, d), (m, e) :: rest) =
            if n <= m then (n, d) :: (m, e) :: rest
            else (m, e) :: ins ((n, d), rest)
    in
      List.foldr ins [] tbl
    end

  fun domains ({ vars, cons } : problem) =
    sortByName (ac3 (vars, cons))

  (* ---- backtracking search ----

     Variables are assigned in insertion order; within a variable, values are
     tried in ascending order (domains are already ascending). When assigning
     `v := value`, every relation touching `v` and another *already-assigned*
     variable must hold. AC-3-pruned domains are used as the starting point. *)

  (* relations touching variable `v`, paired with the partner name and a check
     oriented as `chk (valueOfV, valueOfPartner)`. *)
  fun relationsTouching (cons, v) =
    List.concat
      (List.map
        (fn { x, y, rel } =>
           if x = v andalso y = v then
             []     (* ac3 has already applied it to the domain *)
           else if x = v then
             [(y, fn (a, b) => rel (a, b))]
           else if y = v then
             [(x, fn (a, b) => rel (b, a))]
           else [])
        cons)

  (* the state both searches start from: the variables in the order to assign
     them, with pruned domains, and the check for extending an assignment.
     `assign` maps name -> value for the already-decided prefix. *)
  fun prepare ({ vars, cons } : problem) =
    let
      val pruned = ac3 (vars, cons)
      (* order to assign in: insertion order, with pruned domains *)
      val order = List.map (fn (n, _) => (n, lookup (pruned, n))) vars

      fun consistent (name, value, assign) =
        let val rels = relationsTouching (cons, name) in
          List.all
            (fn (partner, chk) =>
               case List.find (fn (n, _) => n = partner) assign of
                 SOME (_, pv) => chk (value, pv)
               | NONE => true)            (* partner not yet assigned: defer *)
            rels
        end
    in
      (order, consistent)
    end

  fun searchAll p =
    let
      val (order, consistent) = prepare p

      (* accumulate complete assignments (reverse-insertion order) into acc *)
      fun go ([], assign, acc) = assign :: acc
        | go ((name, dom) :: rest, assign, acc) =
            List.foldl
              (fn (value, acc) =>
                 if consistent (name, value, assign) then
                   go (rest, assign @ [(name, value)], acc)
                 else acc)
              acc
              dom

      (* if any pruned domain is empty the problem is unsatisfiable *)
      val anyEmpty = List.exists (fn (_, d) => List.null d) order
      val solutions = if anyEmpty then [] else go (order, [], [])
    in
      (* `go` appends solutions to the front via foldl, so the natural order is
         reversed relative to the depth-first/ascending enumeration; restore it.
         Each assignment is then sorted by variable name. *)
      List.map sortByName (List.rev solutions)
    end

  fun solveAll p = searchAll p

  (* the first solution in the same order, stopping as soon as it is found *)
  fun solve p =
    let
      val (order, consistent) = prepare p
      fun go ([], assign) = SOME assign
        | go ((name, dom) :: rest, assign) =
            let
              fun try [] = NONE
                | try (value :: values) =
                    if consistent (name, value, assign) then
                      case go (rest, assign @ [(name, value)]) of
                        NONE => try values
                      | found => found
                    else try values
            in
              try dom
            end
    in
      if List.exists (fn (_, d) => List.null d) order then NONE
      else Option.map sortByName (go (order, []))
    end
end
