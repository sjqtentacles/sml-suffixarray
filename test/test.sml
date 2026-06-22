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
    in
      Harness.run ()
    end

  val run = runAll
end
