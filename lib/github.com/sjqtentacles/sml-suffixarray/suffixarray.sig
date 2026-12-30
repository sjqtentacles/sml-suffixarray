(* suffixarray.sig

   Suffix arrays, Kasai LCP arrays, the Burrows-Wheeler transform and its
   inverse, and substring search over a suffix array, in pure Standard ML.
   `string` is treated as a sequence of bytes (compared by `Char.ord`).

   Pure and deterministic: no FFI, threads, clock or randomness, so the same
   inputs always produce the same outputs under MLton and Poly/ML. All indices
   are 0-based.

   The suffix array is built by prefix doubling (rank doubling), an
   O(n log^2 n) comparison-based construction. It was chosen over SA-IS for
   robustness and to keep the implementation small and obviously correct; SA-IS
   would only matter for very large inputs.

   The Burrows-Wheeler transform appends a sentinel byte NUL (`\000`), assumed
   to be smaller than every input byte and absent from the input. `bwt s` is
   the last column of the sorted rotations of `s ^ "\000"` (length |s|+1);
   `ibwt` recovers the original `s` (without the sentinel). Both check their
   input: a NUL in `s` raises `Sentinel`, and a string that is not the
   transform of any `s` raises `NotBwt`. *)

signature SUFFIXARRAY =
sig
  (* Suffix array: the suffix start indices of `s` in ascending suffix order.
     e.g. build "banana" = [5,3,1,0,4,2]. *)
  val build : string -> int list

  (* Kasai LCP array aligned to the suffix array order: lcp[0] = 0 and for
     i>0, lcp[i] is the length of the longest common prefix of the suffixes
     at suffix-array positions i-1 and i. e.g. lcp "banana" = [0,1,3,0,0,2]. *)
  val lcp : string -> int list

  exception Sentinel   (* `bwt` input contains the sentinel byte NUL *)
  exception NotBwt     (* `ibwt` input is not the output of `bwt` *)

  (* Burrows-Wheeler transform with an appended NUL sentinel (length |s|+1).
     Raises `Sentinel` if the input contains a NUL. *)
  val bwt : string -> string
  (* Inverse BWT: recovers the original string (sentinel removed). Raises
     `NotBwt` on a non-empty string that `bwt` cannot return; `ibwt ""` is "". *)
  val ibwt : string -> string

  (* A precomputed suffix-array index supporting substring queries. *)
  type index
  val index        : string -> index
  val text         : index -> string
  val suffixArray  : index -> int list

  (* Does `pat` occur in the indexed text? (the empty pattern always does
     for non-empty text). *)
  val contains : index -> string -> bool
  (* Number of occurrences of `pat`. *)
  val count    : index -> string -> int
  (* All start positions of `pat`, in ascending positional order.
     e.g. locate (index "banana") "ana" = [1,3]. *)
  val locate   : index -> string -> int list
end
