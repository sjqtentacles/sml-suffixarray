(* Tests for sml-suffixarray: suffix array (prefix doubling), Kasai LCP,
   BWT/iBWT round-trips, and substring location by binary search. Reference
   vectors use "banana"; construction and queries are cross-checked against
   naive implementations on many inputs. *)

structure Tests =
struct
  open Harness
  structure SX = Suffixarray

  (* naive suffix array: sort suffix start indices by their suffix string *)
  fun naiveSA s =
    let
      val n = String.size s
      fun suf i = String.extract (s, i, NONE)
      fun cmp (a, b) = String.compare (suf a, suf b) = GREATER
      fun msort xs =
        let
          fun merge ([], ys) = ys
            | merge (xs, []) = xs
            | merge (x :: xs, y :: ys) =
                if cmp (x, y) then y :: merge (x :: xs, ys) else x :: merge (xs, y :: ys)
          fun split (a :: b :: r) = let val (p, q) = split r in (a :: p, b :: q) end
            | split r = (r, [])
        in case xs of [] => [] | [x] => [x]
                    | _ => let val (a, b) = split xs in merge (msort a, msort b) end end
    in msort (List.tabulate (n, fn i => i)) end

  fun naiveLocate t pat =
    let
      val m = String.size pat and n = String.size t
      fun at s = let fun go k = k >= m
                                orelse (String.sub (pat, k) = String.sub (t, s + k)
                                        andalso go (k + 1))
                 in go 0 end
    in
      if m = 0 then List.tabulate (n, fn i => i)
      else if m > n then []
      else List.filter at (List.tabulate (n - m + 1, fn i => i))
    end

  val corpus =
    ["banana", "mississippi", "abracadabra", "aaaa", "abcabc", "",
     "a", "abab", "ababab", "the quick brown fox", "aabaaabaaaab",
     "zzzzaaaa", "xyzxyzxyz"]

  fun runAll () =
    let
      val () = section "build: reference vector (banana)"
      val () = checkIntList "SA banana" ([5,3,1,0,4,2], SX.build "banana")
      val () = checkIntList "SA empty" ([], SX.build "")
      val () = checkIntList "SA single" ([0], SX.build "a")
      val () = checkIntList "SA aaaa" ([3,2,1,0], SX.build "aaaa")
      val () = checkIntList "SA abab" ([2,0,3,1], SX.build "abab")

      val () = section "build: cross-check vs naive suffix sort"
      val () =
        List.app
          (fn s => check ("SA = naive [" ^ s ^ "]") (SX.build s = naiveSA s))
          corpus

      val () = section "lcp: reference vector (banana)"
      val () = checkIntList "LCP banana" ([0,1,3,0,0,2], SX.lcp "banana")
      val () = checkIntList "LCP empty" ([], SX.lcp "")
      val () = checkIntList "LCP aaaa" ([0,1,2,3], SX.lcp "aaaa")
      val () = checkInt "LCP length = |s|" (11, List.length (SX.lcp "mississippi"))
      val () =
        check "LCP[0] = 0 for all corpus"
          (List.all (fn s => s = "" orelse hd (SX.lcp s) = 0) corpus)

      val () = section "bwt: reference vector (banana)"
      val bananaBwt = String.implode [#"a",#"n",#"n",#"b",#"\000",#"a",#"a"]
      val () = checkString "BWT banana = annb<NUL>aa" (bananaBwt, SX.bwt "banana")
      val () = checkInt "BWT length |s|+1" (7, String.size (SX.bwt "banana"))
      val () = checkString "ibwt of banana BWT" ("banana", SX.ibwt (SX.bwt "banana"))

      val () = section "bwt/ibwt: round-trip on corpus"
      val () =
        List.app
          (fn s => checkString ("round-trip [" ^ s ^ "]") (s, SX.ibwt (SX.bwt s)))
          corpus

      val () = section "locate: reference vectors (banana / mississippi)"
      val ib = SX.index "banana"
      val () = checkIntList "locate ana in banana" ([1,3], SX.locate ib "ana")
      val () = checkIntList "locate a in banana" ([1,3,5], SX.locate ib "a")
      val () = checkIntList "locate na in banana" ([2,4], SX.locate ib "na")
      val () = checkIntList "locate banana" ([0], SX.locate ib "banana")
      val () = checkIntList "locate absent xyz" ([], SX.locate ib "xyz")
      val im = SX.index "mississippi"
      val () = checkIntList "locate issi" ([1,4], SX.locate im "issi")
      val () = checkIntList "locate ssi" ([2,5], SX.locate im "ssi")
      val () = checkIntList "locate i" ([1,4,7,10], SX.locate im "i")
      val () = checkIntList "locate s" ([2,3,5,6], SX.locate im "s")

      val () = section "count / contains"
      val () = checkInt "count ana" (2, SX.count ib "ana")
      val () = checkInt "count a in banana" (3, SX.count ib "a")
      val () = checkInt "count absent" (0, SX.count ib "q")
      val () = checkBool "contains ana" (true, SX.contains ib "ana")
      val () = checkBool "contains nana" (true, SX.contains ib "nana")
      val () = checkBool "contains anan" (true, SX.contains ib "anan")
      val () = checkBool "contains absent" (false, SX.contains ib "abc")
      val () = checkInt "count i in mississippi" (4, SX.count im "i")
      val () = checkInt "count ss" (2, SX.count im "ss")

      val () = section "index helpers + empty pattern"
      val () = checkString "text accessor" ("banana", SX.text ib)
      val () = checkIntList "suffixArray accessor" ([5,3,1,0,4,2], SX.suffixArray ib)
      val () = checkIntList "locate empty -> all positions" ([0,1,2,3,4,5], SX.locate ib "")
      val () = checkInt "count empty = n" (6, SX.count ib "")

      val () = section "locate: cross-check vs naive on corpus"
      val patterns = ["a","b","ab","ba","aa","ssi","iss","an","na","x","abc","z","p"]
      val () =
        List.app
          (fn s =>
             let val idx = SX.index s
             in
               List.app
                 (fn p =>
                    check ("locate = naive [" ^ s ^ "/" ^ p ^ "]")
                          (SX.locate idx p = naiveLocate s p))
                 patterns
             end)
          ["banana", "mississippi", "aaaa", "abcabc"]
      val () = section "Suffixarray: properties (sml-check, seed 0wx1)"
      val seed : Check.seed = 0wx1

      (* Small alphabet so collisions/repeats (the interesting case for
         suffix sorting) show up often; strings stay short so the naive
         O(n^2 log n) references above stay fast. *)
      val genChar = Check.elements [#"a", #"b", #"c"]
      val genString = Check.map String.implode (Check.listOf genChar)
      val genPattern = Check.map String.implode (Check.listOf genChar)
      fun showStr s = "\"" ^ s ^ "\""
      fun showStr2 (s, p) = "s=\"" ^ s ^ "\" pat=\"" ^ p ^ "\""

      (* common-prefix length of the suffixes of `s` starting at i and j,
         computed directly (independent of the library's own machinery). *)
      fun cpl (s, i, j) =
        let
          val n = String.size s
          fun go k =
            if i + k >= n orelse j + k >= n then k
            else if String.sub (s, i + k) = String.sub (s, j + k) then go (k + 1)
            else k
        in
          go 0
        end

      (* build matches the naive suffix sort. *)
      val () =
        Harness.check "prop: build matches naive suffix sort"
          (case Check.quickCheck
                  (Check.forAll genString showStr (fn s => SX.build s = naiveSA s)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* build s is a permutation of 0..size s - 1: right length, and every
         index in range is present. *)
      val () =
        Harness.check "prop: build is a permutation of 0..size s - 1"
          (case Check.quickCheck
                  (Check.forAll genString showStr
                     (fn s =>
                        let
                          val sa = SX.build s
                          val n = String.size s
                        in
                          List.length sa = n
                          andalso List.all (fn i => List.exists (fn x => x = i) sa)
                                           (List.tabulate (n, fn i => i))
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* locate matches a naive manual substring search. *)
      val () =
        Harness.check "prop: locate matches naive substring search"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple2 (genString, genPattern)) showStr2
                     (fn (s, p) => SX.locate (SX.index s) p = naiveLocate s p)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* ibwt inverts bwt for arbitrary strings, not just the fixed corpus. *)
      val () =
        Harness.check "prop: ibwt inverts bwt"
          (case Check.quickCheck
                  (Check.forAll genString showStr (fn s => SX.ibwt (SX.bwt s) = s)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* count always equals the length of locate's result. *)
      val () =
        Harness.check "prop: count equals length of locate"
          (case Check.quickCheck
                  (Check.forAll (Check.tuple2 (genString, genPattern)) showStr2
                     (fn (s, p) =>
                        let val idx = SX.index s
                        in SX.count idx p = List.length (SX.locate idx p) end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* lcp[i] (i>0) is exactly the common-prefix length of the suffixes at
         SA positions i-1 and i, computed independently via `cpl`. *)
      val () =
        Harness.check "prop: lcp[i] matches an independent common-prefix length"
          (case Check.quickCheck
                  (Check.forAll genString showStr
                     (fn s =>
                        let
                          val sa = SX.build s
                          val ls = SX.lcp s
                          val n = String.size s
                        in
                          n = 0 orelse
                          (List.length ls = n
                           andalso List.nth (ls, 0) = 0
                           andalso List.all
                                     (fn k =>
                                        List.nth (ls, k) =
                                        cpl (s, List.nth (sa, k - 1), List.nth (sa, k)))
                                     (List.tabulate (n - 1, fn i => i + 1)))
                        end)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () = section "bwt / ibwt: input checks"
      fun raisesSentinel s = (ignore (SX.bwt s); false) handle SX.Sentinel => true | _ => false
      fun raisesNotBwt s = (ignore (SX.ibwt s); false) handle SX.NotBwt => true | _ => false
      val () = check "bwt rejects a NUL anywhere in the input"
                 (List.all raisesSentinel ["a\000", "\000a", "\000", "a\000b"])
      val () = checkString "bwt \"\" is the sentinel alone" ("\000", SX.bwt "")
      val () = checkString "ibwt \"\" is \"\"" ("", SX.ibwt "")
      val () = checkString "round-trip with byte 1 and byte 255"
                 ("\255\001a\001", SX.ibwt (SX.bwt "\255\001a\001"))
      val () = check "ibwt rejects a string with no sentinel" (raisesNotBwt "annb")
      val () = check "ibwt rejects two sentinels" (raisesNotBwt "a\000\000")
      val () = check "ibwt rejects one sentinel but no full cycle" (raisesNotBwt "\000ab")
      (* over all strings of length 1..5 on {NUL,a,b}: accepted <=> an image of bwt *)
      fun strings 0 = [""]
        | strings k = List.concat (List.map (fn s => ["\000" ^ s, "a" ^ s, "b" ^ s])
                                            (strings (k - 1)))
      val inputs = List.concat (List.map strings [1, 2, 3, 4, 5])
      val images = List.mapPartial (fn s => SOME (SX.bwt s) handle SX.Sentinel => NONE)
                                   ("" :: inputs)
      val () = check "ibwt accepts exactly the images of bwt"
                 (List.all (fn l => raisesNotBwt l
                                    <> List.exists (fn x => x = l) images) inputs)
    in
      Harness.run ()
    end

  val run = runAll
end
