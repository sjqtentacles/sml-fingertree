(* Tests for sml-fingertree: 2-3 finger tree as a persistent sequence / deque.

   The finger tree is cross-checked against the obvious list model: `toList` of a
   built tree must equal the list it was built from, `index` must agree with
   `List.nth`, `append` must equal list append (and be associative), and the
   deque operations (`cons`/`snoc`/`viewL`/`viewR`) must mirror front/back list
   operations. Large 200-element round-trips exercise the deep spine. *)

structure Tests =
struct
  open Harness

  structure F = Fingertree

  fun fromTo a b = List.tabulate (b - a + 1, fn i => a + i)
  val n200 = fromTo 1 200
  (* a scrambled permutation of 1..200 (stride 73, coprime to 200) *)
  val scram = List.tabulate (200, fn i => (i * 73) mod 200 + 1)

  fun runAll () =
    let
      val () = section "Empty"
      val e : int F.t = F.empty
      val () = checkBool "isEmpty" (true, F.isEmpty e)
      val () = checkInt "length 0" (0, F.length e)
      val () = checkBool "viewL NONE" (true, not (Option.isSome (F.viewL e)))
      val () = checkBool "viewR NONE" (true, not (Option.isSome (F.viewR e)))
      val () = checkIntList "toList []" ([], F.toList e)
      val () = checkBool "fromList [] empty" (true, F.isEmpty (F.fromList ([] : int list)))

      val () = section "cons / snoc ordering"
      val c3 = F.cons 1 (F.cons 2 (F.cons 3 F.empty))
      val () = checkIntList "cons builds front-first" ([1,2,3], F.toList c3)
      val s3 = F.snoc 3 (F.snoc 2 (F.snoc 1 F.empty))
      val () = checkIntList "snoc builds back-last" ([1,2,3], F.toList s3)
      val () = checkInt "length after cons" (3, F.length c3)
      val mix = F.snoc 3 (F.cons 0 (F.snoc 2 (F.cons 1 F.empty)))
      val () = checkIntList "interleaved cons/snoc" ([0,1,2,3], F.toList mix)

      val () = section "fromList / toList round trip"
      val t = F.fromList n200
      val () = checkInt "length 200" (200, F.length t)
      val () = checkIntList "round trip 1..200" (n200, F.toList t)
      val ts = F.fromList scram
      val () = checkIntList "round trip scrambled" (scram, F.toList ts)
      val () = checkInt "scrambled length" (200, F.length ts)

      val () = section "head / last / viewL / viewR"
      val () = checkInt "head" (1, F.head t)
      val () = checkInt "last" (200, F.last t)
      val () = checkBool "viewL splits head"
                 (true, case F.viewL t of SOME (x, r) => x = 1 andalso F.toList r = fromTo 2 200 | NONE => false)
      val () = checkBool "viewR splits last"
                 (true, case F.viewR t of SOME (x, r) => x = 200 andalso F.toList r = fromTo 1 199 | NONE => false)
      val () = checkRaises "head empty raises" (fn () => F.head F.empty)
      val () = checkRaises "last empty raises" (fn () => F.last F.empty)

      val () = section "viewL drains in order"
      val drained =
        let fun go (acc, ft) = case F.viewL ft of NONE => List.rev acc
                                                 | SOME (x, ft') => go (x :: acc, ft')
        in go ([], ts) end
      val () = checkIntList "viewL full drain = scrambled" (scram, drained)
      val drainedR =
        let fun go (acc, ft) = case F.viewR ft of NONE => acc
                                                | SOME (x, ft') => go (x :: acc, ft')
        in go ([], ts) end
      val () = checkIntList "viewR full drain = scrambled" (scram, drainedR)

      val () = section "index matches List.nth"
      val () = checkBool "every index (1..200)"
                 (true, List.all (fn i => F.index t i = List.nth (n200, i))
                                 (List.tabulate (200, fn i => i)))
      val () = checkBool "every index (scrambled)"
                 (true, List.all (fn i => F.index ts i = List.nth (scram, i))
                                 (List.tabulate (200, fn i => i)))
      val () = checkInt "index 0" (1, F.index t 0)
      val () = checkInt "index 199" (200, F.index t 199)
      val () = checkRaises "index -1 raises" (fn () => F.index t ~1)
      val () = checkRaises "index 200 raises" (fn () => F.index t 200)

      val () = section "append vs list append"
      val la = fromTo 1 30 and lb = fromTo 31 75 and lc = fromTo 76 200
      val fa = F.fromList la and fb = F.fromList lb and fc = F.fromList lc
      val () = checkIntList "append a b" (la @ lb, F.toList (F.append fa fb))
      val () = checkInt "append length" (200, F.length (F.append (F.append fa fb) fc))
      val () = checkIntList "left assoc" (la @ lb @ lc, F.toList (F.append (F.append fa fb) fc))
      val () = checkIntList "right assoc" (la @ lb @ lc, F.toList (F.append fa (F.append fb fc)))
      val () = checkIntList "append empty L" (la, F.toList (F.append F.empty fa))
      val () = checkIntList "append empty R" (la, F.toList (F.append fa F.empty))
      val () = checkBool "associativity"
                 (true, F.toList (F.append (F.append fa fb) fc)
                        = F.toList (F.append fa (F.append fb fc)))

      val () = section "splitAt"
      val () = checkBool "split at every boundary recombines + halves match list"
                 (true,
                  List.all
                    (fn i =>
                       let val (l, r) = F.splitAt t i
                       in F.toList l = List.take (n200, i)
                          andalso F.toList r = List.drop (n200, i)
                          andalso F.toList (F.append l r) = n200
                       end)
                    (List.tabulate (201, fn i => i)))
      val (l50, r50) = F.splitAt t 50
      val () = checkIntList "split left 50" (fromTo 1 50, F.toList l50)
      val () = checkIntList "split right 150" (fromTo 51 200, F.toList r50)
      val () = checkInt "split lengths sum" (200, F.length l50 + F.length r50)
      val (lz, rz) = F.splitAt t 0
      val () = checkBool "split at 0 -> empty left" (true, F.isEmpty lz)
      val () = checkIntList "split at 0 -> full right" (n200, F.toList rz)

      val () = checkBool "split at length -> empty right" (true, F.isEmpty (#2 (F.splitAt t 200)))
      val () = checkBool "split at ~1 clamps to 0"
                 (true, let val (l, r) = F.splitAt t ~1
                        in F.isEmpty l andalso F.toList r = n200 end)
      val () = checkBool "split at n + 1 clamps to n"
                 (true, let val (l, r) = F.splitAt t 201
                        in F.toList l = n200 andalso F.isEmpty r end)
      val () = checkBool "split empty"
                 (true, let val (l, r) = F.splitAt (F.empty : int F.t) 0
                        in F.isEmpty l andalso F.isEmpty r end)

      (* Trees of every length 0..60 built three ways, so that the digits and
         middle spines differ; both halves are then used as deques. *)
      val () = section "splitAt: halves are sound trees"
      fun drainR ft = case F.viewR ft of NONE => [] | SOME (x, ft') => x :: drainR ft'
      fun halfOk (ft, xs) =
        F.length ft = length xs
        andalso F.toList ft = xs
        andalso drainR ft = List.rev xs
        andalso List.all (fn i => F.index ft i = List.nth (xs, i))
                         (List.tabulate (length xs, fn i => i))
        andalso F.toList (F.append (F.snoc ~1 ft) (F.cons ~2 ft)) = xs @ [~1, ~2] @ xs
      fun splitsOk (ft, xs) =
        List.all (fn i =>
                    let val (l, r) = F.splitAt ft i
                    in halfOk (l, List.take (xs, i)) andalso halfOk (r, List.drop (xs, i)) end)
                 (List.tabulate (length xs + 1, fn i => i))
      val lens = List.tabulate (61, fn n => n)
      fun bySnoc xs = List.foldl (fn (x, ft) => F.snoc x ft) F.empty xs
      fun byAppend xs =
        let val k = length xs div 3
        in F.append (bySnoc (List.take (xs, k))) (F.fromList (List.drop (xs, k))) end
      fun allLens build =
        List.all (fn n => let val xs = fromTo 1 n in splitsOk (build xs, xs) end) lens
      val () = checkBool "cons-built, every length and position" (true, allLens F.fromList)
      val () = checkBool "snoc-built, every length and position" (true, allLens bySnoc)
      val () = checkBool "append-built, every length and position" (true, allLens byAppend)

      (* 2^30 elements by doubling. Splitting one element at a time could not
         finish here. *)
      val () = section "huge shared sequences"
      fun doubled (0, ft) = ft
        | doubled (k, ft) = doubled (k - 1, F.append ft ft)
      val two30 = doubled (28, F.fromList [0, 1, 2, 3])
      val () = checkInt "28 doublings of 4" (1073741824, F.length two30)
      val (hl, hr) = F.splitAt two30 600000002
      val () = checkInt "left length" (600000002, F.length hl)
      val () = checkInt "right length" (473741822, F.length hr)
      val () = checkIntList "elements around the split" ([1, 2, 3],
                 [F.last hl, F.head hr, F.index hr 1])
      val () = checkInt "halves append back" (1073741824, F.length (F.append hl hr))

      val () = section "length limit"
      fun raisesSize f = (ignore (f ()); false) handle Size => true
      val almost = #1 (F.splitAt two30 1073741823)
      val full = F.append two30 almost
      val () = checkInt "2^31 - 1 elements" (2147483647, F.length full)
      val () = checkInt "last index" (2, F.index full 2147483646)
      val () = checkBool "append to 2^31 raises Size" (true, raisesSize (fn () => F.append two30 two30))
      val () = checkBool "cons past the limit raises Size" (true, raisesSize (fn () => F.cons 0 full))
      val () = checkBool "snoc past the limit raises Size" (true, raisesSize (fn () => F.snoc 0 full))
      val () = checkInt "append empty at the limit" (2147483647, F.length (F.append full F.empty))

      val () = section "deque behaviour"
      val d = F.snoc 4 (F.snoc 3 (F.cons 1 (F.cons 0 (F.fromList [2]))))
      (* cons 0, cons 1 onto [2] -> [1,0,2]? careful: cons prepends *)
      (* fromList [2] = [2]; cons 0 -> [0,2]; cons 1 -> [1,0,2]; snoc 3 -> [1,0,2,3]; snoc 4 -> [1,0,2,3,4] *)
      val () = checkIntList "deque assembled" ([1,0,2,3,4], F.toList d)
      val () = checkInt "deque head" (1, F.head d)
      val () = checkInt "deque last" (4, F.last d)
      val () = checkBool "pop front then back"
                 (true,
                  case F.viewL d of
                      SOME (x, d1) =>
                        (case F.viewR d1 of
                             SOME (y, d2) => x = 1 andalso y = 4 andalso F.toList d2 = [0,2,3]
                           | NONE => false)
                    | NONE => false)

      val () = section "persistence"
      val base = F.fromList [1,2,3]
      val b2 = F.cons 0 base
      val b3 = F.snoc 4 base
      val () = checkIntList "original unchanged" ([1,2,3], F.toList base)
      val () = checkIntList "cons branch" ([0,1,2,3], F.toList b2)
      val () = checkIntList "snoc branch" ([1,2,3,4], F.toList b3)

      val () = section "properties (sml-check, seed 0wx1)"
      val seed : Check.seed = 0wx1
      val smallInt = Check.choose (~1000, 1000)
      val genList = Check.listOf smallInt
      fun showIntList xs = "[" ^ String.concatWith "," (List.map Int.toString xs) ^ "]"
      fun showPair (xs, ys) = showIntList xs ^ " / " ^ showIntList ys
      fun showIntPair (x, xs) = Int.toString x ^ " / " ^ showIntList xs

      (* fromList xs then toList reproduces xs exactly. *)
      val () =
        Harness.check "prop: fromList/toList round-trips"
          (case Check.quickCheck
                  (Check.forAll genList showIntList
                     (fn xs => F.toList (F.fromList xs) = xs)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* length always agrees with the length of toList. *)
      val () =
        Harness.check "prop: length = List.length o toList"
          (case Check.quickCheck
                  (Check.forAll genList showIntList
                     (fn xs => F.length (F.fromList xs) = List.length xs)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* cons x t then viewL immediately yields (x, t) back. *)
      val () =
        Harness.check "prop: cons x t; viewL = SOME (x, t)"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple2 (smallInt, genList)) showIntPair
                     (fn (x, xs) =>
                        let val t = F.fromList xs
                        in case F.viewL (F.cons x t) of
                               SOME (y, t') => y = x andalso F.toList t' = xs
                             | NONE => false
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* snoc x t then viewR immediately yields (x, t) back. *)
      val () =
        Harness.check "prop: snoc x t; viewR = SOME (x, t)"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple2 (smallInt, genList)) showIntPair
                     (fn (x, xs) =>
                        let val t = F.fromList xs
                        in case F.viewR (F.snoc x t) of
                               SOME (y, t') => y = x andalso F.toList t' = xs
                             | NONE => false
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* append's toList equals the concatenation of the two toLists. *)
      val () =
        Harness.check "prop: toList (append a b) = toList a @ toList b"
          (case Check.quickCheck
                  (Check.forAll
                     (Check.tuple2 (genList, genList)) showPair
                     (fn (xs, ys) =>
                        F.toList (F.append (F.fromList xs) (F.fromList ys))
                        = xs @ ys)) of
               Check.Passed _ => true
             | Check.Failed _ => false)
    in
      Harness.run ()
    end

  val run = runAll
end
