# sml-suffixarray

[![CI](https://github.com/sjqtentacles/sml-suffixarray/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-suffixarray/actions/workflows/ci.yml)

Suffix arrays, Kasai LCP arrays, the Burrows-Wheeler transform (and its
inverse), and suffix-array substring search, in pure Standard ML over `string`
treated as bytes.

No dependencies, no FFI, no threads, no clock, no randomness: the same inputs
always produce the same outputs under **MLton** and **Poly/ML**. All indices
are 0-based.

- **`build`** — the suffix array (sorted suffix start indices). e.g.
  `build "banana" = [5,3,1,0,4,2]`.
- **`lcp`** — the Kasai longest-common-prefix array, aligned to suffix-array
  order. e.g. `lcp "banana" = [0,1,3,0,0,2]`.
- **`bwt` / `ibwt`** — Burrows-Wheeler transform with an appended NUL sentinel,
  and its exact inverse.
- **`index` / `contains` / `count` / `locate`** — O(|pat| log n) substring
  queries by binary search on the suffix array.

## Construction choice

The suffix array is built by **prefix doubling** (rank doubling), an
O(n log²n) comparison-based construction. This was chosen over SA-IS
deliberately: it is small, robustly correct, and identical across compilers;
SA-IS would only matter at very large scale. The choice is noted here per the
project's design rules.

## API

```sml
structure Suffixarray : sig
  exception Sentinel                       (* bwt input contains a NUL *)
  exception NotBwt                         (* ibwt input is not a transform *)

  val build : string -> int list           (* suffix start indices, sorted *)
  val lcp   : string -> int list           (* Kasai LCP, aligned to SA order *)
  val bwt   : string -> string             (* BWT with NUL sentinel (length |s|+1) *)
  val ibwt  : string -> string             (* inverse BWT (sentinel removed) *)

  type index
  val index       : string -> index
  val text        : index -> string
  val suffixArray : index -> int list
  val contains : index -> string -> bool
  val count    : index -> string -> int
  val locate   : index -> string -> int list   (* start positions, ascending *)
end
```

The BWT appends the sentinel byte `\000`, assumed smaller than every input
byte and absent from the input; `ibwt (bwt s) = s` for any such `s`. `bwt`
raises `Sentinel` if the input contains a NUL, and `ibwt` raises `NotBwt` on a
non-empty string that is not the transform of anything (`ibwt ""` is `""`).
`locate`
returns positions in ascending positional order; the empty pattern matches at
every position `0..|text|-1`.

## Example

```sml
val [5,3,1,0,4,2] = Suffixarray.build "banana"
val [0,1,3,0,0,2] = Suffixarray.lcp "banana"
val "banana"      = Suffixarray.ibwt (Suffixarray.bwt "banana")

val idx = Suffixarray.index "banana"
val [1,3] = Suffixarray.locate idx "ana"     (* both occurrences *)
val 2     = Suffixarray.count idx "ana"
val true  = Suffixarray.contains idx "nana"
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints
(the sentinel byte is shown as `<NUL>`):

```
Suffix array of "banana":
  build = [5,3,1,0,4,2]
  lcp   = [0,1,3,0,0,2]

Burrows-Wheeler transform of "banana":
  bwt   = annb<NUL>aa
  ibwt  = banana

Substring location in "mississippi":
  locate "issi" = [1,4]  (count 2)
  locate "ssi" = [2,5]  (count 2)
  locate "i" = [1,4,7,10]  (count 4)
  locate "s" = [2,3,5,6]  (count 4)
  locate "abc" = []  (count 0)
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-suffixarray
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-suffixarray/suffixarray.mlb` from
your own `.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild`
(Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-suffixarray/
  suffixarray.sig   SUFFIXARRAY signature
  suffixarray.sml   prefix-doubling SA, Kasai LCP, BWT/iBWT, SA search
  sources.mlb       ordered source list
  suffixarray.mlb   public basis
examples/
  demo.sml          SA + LCP + BWT + locate walkthrough
test/
  harness.sml       shared assertion harness
  test.sml          banana reference vectors + naive cross-checks (127 checks)
  entry.sml / main.sml
tools/polybuild     Poly/ML build wrapper
```

## Tests

127 deterministic checks. Reference vectors on `"banana"`: suffix array
`[5,3,1,0,4,2]`, Kasai LCP `[0,1,3,0,0,2]`, BWT `annb<NUL>aa` round-tripping
through `ibwt`, and `locate "ana" = [1,3]`; plus `mississippi` location of
`"issi"`/`"ssi"`/`"i"`/`"s"`. The suffix array is cross-checked against a
naive suffix sort, `locate` against a naive scanner, and `bwt`/`ibwt` round
trips are verified over a corpus (including the empty string). Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
