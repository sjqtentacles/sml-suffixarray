(* demo.sml - suffix array + LCP of "banana", a BWT round-trip, and substring
   location via binary search. Deterministic: identical output on every run
   and both compilers. The sentinel byte (NUL) is shown as <NUL>. *)

structure SX = Suffixarray

fun ints xs = "[" ^ String.concatWith "," (List.map Int.toString xs) ^ "]"
fun showByte c = if c = #"\000" then "<NUL>" else String.str c
fun showStr s = String.concat (List.map showByte (String.explode s))

val () = print "Suffix array of \"banana\":\n"
val () = print ("  build = " ^ ints (SX.build "banana") ^ "\n")
val () = print ("  lcp   = " ^ ints (SX.lcp "banana") ^ "\n")

val () = print "\nBurrows-Wheeler transform of \"banana\":\n"
val b = SX.bwt "banana"
val () = print ("  bwt   = " ^ showStr b ^ "\n")
val () = print ("  ibwt  = " ^ SX.ibwt b ^ "\n")

val () = print "\nSubstring location in \"mississippi\":\n"
val idx = SX.index "mississippi"
val () =
  List.app
    (fn p => print ("  locate \"" ^ p ^ "\" = " ^ ints (SX.locate idx p)
                    ^ "  (count " ^ Int.toString (SX.count idx p) ^ ")\n"))
    ["issi", "ssi", "i", "s", "abc"]
