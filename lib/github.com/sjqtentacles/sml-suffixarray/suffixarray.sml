(* suffixarray.sml - suffix array (prefix doubling), Kasai LCP, BWT/iBWT,
   and binary-search substring location.

   Construction and queries use mutable arrays internally; everything is
   hidden behind the sealed structure so each public function is a pure value
   producing byte-identical results on MLton and Poly/ML. *)

structure Suffixarray :> SUFFIXARRAY =
struct

  fun ordAt (s, i) = Char.ord (String.sub (s, i))

  (* generic stable-ish merge sort over a list with an order comparator *)
  fun mergeSort cmp xs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (x :: xs, y :: ys) =
            if cmp (x, y) = GREATER then y :: merge (x :: xs, ys)
            else x :: merge (xs, y :: ys)
      fun split (z :: w :: rest) =
            let val (a, b) = split rest in (z :: a, w :: b) end
        | split rest = (rest, [])
    in
      case xs of
        [] => [] | [x] => [x]
      | _ => let val (a, b) = split xs in merge (mergeSort cmp a, mergeSort cmp b) end
    end

  (* ---------------------------------------------------------------- *)
  (* Suffix array by prefix doubling: O(n log^2 n).                    *)
  (* ---------------------------------------------------------------- *)
  fun build s =
    let
      val n = String.size s
    in
      if n = 0 then []
      else
        let
          val rank = Array.tabulate (n, fn i => ordAt (s, i))
          fun secondKey k i = if i + k < n then Array.sub (rank, i + k) else ~1
          fun keyOf k i = (Array.sub (rank, i), secondKey k i)
          fun cmp k (a, b) =
            case Int.compare (Array.sub (rank, a), Array.sub (rank, b)) of
              EQUAL => Int.compare (secondKey k a, secondKey k b)
            | o' => o'
          fun doubling k =
            let
              val sorted = mergeSort (cmp k) (List.tabulate (n, fn i => i))
              val arr = Array.fromList sorted
              val nr = Array.array (n, 0)
              val () = Array.update (nr, Array.sub (arr, 0), 0)
              fun assign (i, r) =
                if i >= n then r
                else
                  let
                    val a = Array.sub (arr, i - 1) and b = Array.sub (arr, i)
                    val r' = if keyOf k a = keyOf k b then r else r + 1
                  in Array.update (nr, b, r'); assign (i + 1, r') end
              val maxr = assign (1, 0)
              val () = Array.copy { src = nr, dst = rank, di = 0 }
            in
              if maxr = n - 1 then sorted else doubling (k * 2)
            end
        in doubling 1 end
    end

  (* ---------------------------------------------------------------- *)
  (* Kasai LCP array.                                                  *)
  (* ---------------------------------------------------------------- *)
  fun lcp s =
    let
      val n = String.size s
    in
      if n = 0 then []
      else
        let
          val sa = Array.fromList (build s)
          val rankOf = Array.array (n, 0)
          val () = Array.appi (fn (i, v) => Array.update (rankOf, v, i)) sa
          val lcpArr = Array.array (n, 0)
          fun go (i, h) =
            if i >= n then ()
            else
              let val r = Array.sub (rankOf, i)
              in
                if r > 0 then
                  let
                    val j = Array.sub (sa, r - 1)
                    fun ext h = if i + h < n andalso j + h < n
                                   andalso ordAt (s, i + h) = ordAt (s, j + h)
                                then ext (h + 1) else h
                    val h' = ext h
                  in
                    Array.update (lcpArr, r, h');
                    go (i + 1, if h' > 0 then h' - 1 else 0)
                  end
                else go (i + 1, 0)
              end
          val () = go (0, 0)
        in Array.foldr (op ::) [] lcpArr end
    end

  (* ---------------------------------------------------------------- *)
  (* Burrows-Wheeler transform (NUL sentinel) and its inverse.         *)
  (* ---------------------------------------------------------------- *)
  exception Sentinel
  exception NotBwt

  fun isNul c = c = #"\000"

  fun bwt s =
    let
      val () = if CharVector.exists isNul s then raise Sentinel else ()
      val s' = s ^ "\000"
      val m = String.size s'
      val sa = build s'
    in
      String.implode (List.map (fn i => String.sub (s', (i + m - 1) mod m)) sa)
    end

  fun ibwt l =
    let
      val m = String.size l
      val nuls = CharVector.foldl (fn (c, k) => if isNul c then k + 1 else k) 0 l
    in
      if m = 0 then ""
      else if nuls <> 1 then raise NotBwt
      else
        let
          val la = Array.tabulate (m, fn i => String.sub (l, i))
          (* stable sort positions by (char, index): F-row k came from L-row T[k] *)
          val t = Array.fromList
                    (mergeSort
                       (fn (a, b) =>
                          case Char.compare (Array.sub (la, a), Array.sub (la, b)) of
                            EQUAL => Int.compare (a, b) | o' => o')
                       (List.tabulate (m, fn i => i)))
          val buf = Array.array (m, #"\000")
          (* `l` is a transform iff the walk from row 0 is one cycle through
             all m rows, i.e. first comes back to row 0 after m steps *)
          fun walk (k, row) =
            if k >= m then ()
            else if k > 0 andalso row = 0 then raise NotBwt
            else
              let val row' = Array.sub (t, row)
              in Array.update (buf, k, Array.sub (la, row')); walk (k + 1, row') end
          val () = walk (0, 0)
          (* buf[0] is the sentinel; the original follows it *)
        in String.implode (List.tabulate (m - 1, fn i => Array.sub (buf, i + 1))) end
    end

  (* ---------------------------------------------------------------- *)
  (* Index + substring location via binary search on the SA.           *)
  (* ---------------------------------------------------------------- *)
  type index = { text : string, sa : int array }

  fun index s = { text = s, sa = Array.fromList (build s) }
  fun text ({ text = t, ... } : index) = t
  fun suffixArray ({ sa, ... } : index) = Array.foldr (op ::) [] sa

  (* compare pat against the suffix of text starting at `start`, only over the
     first |pat| chars: EQUAL means pat is a prefix of that suffix. *)
  fun cmpPatSuffix (t, pat, start) =
    let
      val m = String.size pat and n = String.size t
      fun go k =
        if k >= m then EQUAL
        else if start + k >= n then GREATER   (* suffix exhausted: pat is larger *)
        else
          case Char.compare (String.sub (pat, k), String.sub (t, start + k)) of
            EQUAL => go (k + 1) | o' => o'
    in go 0 end

  fun bounds ({ text = t, sa } : index) pat =
    let
      val n = Array.length sa
      fun lo (a, b) =
        if a >= b then a
        else
          let val mid = (a + b) div 2
          in
            if cmpPatSuffix (t, pat, Array.sub (sa, mid)) = GREATER
            then lo (mid + 1, b) else lo (a, mid)
          end
      fun hi (a, b) =
        if a >= b then a
        else
          let val mid = (a + b) div 2
          in
            if cmpPatSuffix (t, pat, Array.sub (sa, mid)) = LESS
            then hi (a, mid) else hi (mid + 1, b)
          end
    in (lo (0, n), hi (0, n)) end

  fun count idx pat =
    let val (l, h) = bounds idx pat in h - l end

  fun contains idx pat = count idx pat > 0

  fun locate (idx as { sa, ... } : index) pat =
    let
      val (l, h) = bounds idx pat
      val positions = List.tabulate (h - l, fn i => Array.sub (sa, l + i))
    in mergeSort Int.compare positions end
end
