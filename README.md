# sml-buffer

[![CI](https://github.com/sjqtentacles/sml-buffer/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-buffer/actions/workflows/ci.yml)

A small, portable growable byte/char buffer for Standard ML.

`sml-buffer` gives you a mutable, doubling buffer for assembling strings out
of many small fragments without the O(n^2) cost of repeated `^`
concatenation. It is the workhorse for building HTTP responses, serialized
messages, and any other place a server emits a stream of pieces.

Pure Standard ML using only the Basis library -- no dependencies. Verified on
**MLton** and **Poly/ML**; the test suite produces byte-for-byte identical
output across both.

## API

From `structure Buffer`:

```sml
type buffer
val new          : int -> buffer          (* initial capacity hint *)
val empty        : unit -> buffer
val length       : buffer -> int
val isEmpty      : buffer -> bool
val capacity     : buffer -> int           (* allocated bytes (>= length) *)

(* appends (mutate in place) *)
val addChar      : buffer -> char -> unit
val addString    : buffer -> string -> unit
val addSubstring : buffer -> substring -> unit
val addBuffer    : buffer -> buffer -> unit
val addChars     : buffer -> char -> int -> unit   (* char repeated n times *)
val addInt       : buffer -> int -> unit           (* decimal rendering *)
val addLine      : buffer -> string -> unit        (* string + newline *)

(* read *)
val contents     : buffer -> string
val contentsSlice : buffer -> int -> int -> string (* [start, start+len) *)
val sub          : buffer -> int -> char
val last         : buffer -> char option
val appChars     : (char -> unit) -> buffer -> unit
val foldChars    : (char * 'a -> 'a) -> 'a -> buffer -> 'a

(* mutate *)
val update       : buffer -> int -> char -> unit   (* overwrite byte i *)
val clear        : buffer -> unit
val truncate     : buffer -> int -> unit           (* keep first n bytes *)
val reserve      : buffer -> int -> unit           (* grow capacity *)

(* one-shot builders *)
val build        : (buffer -> unit) -> string
val concat       : string list -> string
val concatWith   : string -> string list -> string

(* bytes: a char and a Word8.word are the same stored byte *)
val addWord8      : buffer -> Word8.word -> unit
val addBytes      : buffer -> Word8Vector.vector -> unit
val addBytesSlice : buffer -> Word8VectorSlice.slice -> unit
val addWord16BE   : buffer -> word -> unit          (* low 16 bits *)
val addWord16LE   : buffer -> word -> unit
val addWord32BE   : buffer -> Word32.word -> unit
val addWord32LE   : buffer -> Word32.word -> unit
val addWord64BE   : buffer -> Word64.word -> unit
val addWord64LE   : buffer -> Word64.word -> unit
val patchWord32BE : buffer -> int -> Word32.word -> unit  (* overwrite 4 bytes at pos *)
val patchWord32LE : buffer -> int -> Word32.word -> unit
val toBytes       : buffer -> Word8Vector.vector
val fromBytes     : Word8Vector.vector -> buffer

(* text: numbers are written with `-`, not SML's `~` *)
val addBool       : buffer -> bool -> unit
val addIntDec     : buffer -> int -> unit           (* ~12 -> "-12" *)
val addIntFmt     : buffer -> StringCvt.radix -> int -> unit   (* HEX ~255 -> "-FF" *)
val addIntPadded  : buffer -> {width : int, pad : char} -> int -> unit
val addHexByte    : buffer -> Word8.word -> unit    (* 0wxAB -> "ab" *)
val addRealFixed  : buffer -> int -> real -> unit   (* 2 ~3.14159 -> "-3.14" *)
val addUtf8       : buffer -> word -> unit          (* one code point, 1-4 bytes *)
val addList       : buffer -> char list -> unit
val addSeparated  : buffer -> string -> ('a -> unit) -> 'a list -> unit
val addTranslated : buffer -> (char -> string) -> string -> unit

(* construction and comparison *)
val fromString    : string -> buffer
val clone         : buffer -> buffer                (* independent copy *)
val equal         : buffer * buffer -> bool         (* same live bytes *)
val compare       : buffer * buffer -> order        (* as String.compare *)

(* editing in place *)
val insert        : buffer -> int -> string -> unit         (* before index pos *)
val deleteRange   : buffer -> int -> int -> unit            (* start, count *)
val replaceRange  : buffer -> int -> int -> string -> unit  (* start, count, new text *)
val reverse       : buffer -> unit
val mapInPlace    : (char -> char) -> buffer -> unit
val shrinkToFit   : buffer -> unit                  (* capacity := max (length, 16) *)

(* search and indexed traversal *)
val indexOfChar   : buffer -> int -> char -> int option     (* from position *)
val indexOfString : buffer -> int -> string -> int option
val lastIndexOfChar : buffer -> char -> int option
val startsWith    : buffer -> string -> bool
val endsWith      : buffer -> string -> bool
val appi          : (int * char -> unit) -> buffer -> unit
val foldi         : (int * char * 'a -> 'a) -> 'a -> buffer -> 'a
```

`sub`, `update`, and `contentsSlice` raise `Subscript` on an out-of-range
index; `last` returns `NONE` for an empty buffer. `truncate b n` drops
everything past the first `n` bytes (a no-op when `n >= length`, clears when
`n < 0`) while keeping the allocated capacity; `reserve` only ever grows it,
and `shrinkToFit` gives the slack back.

Bytes. The fixed-width appends write unsigned integers most significant byte
first (`BE`) or least significant byte first (`LE`). `patchWord32BE`/`LE`
overwrite four bytes that are already there, which is how a length prefix is
back-filled; they raise `Subscript` unless all four bytes are inside the live
range.

Text. `addInt` writes SML's `~` for a negative number; `addIntDec`,
`addIntFmt`, `addIntPadded` and `addRealFixed` write `-`. `addIntPadded` counts
the sign towards `width`, never cuts a rendering that is wider, and puts the
padding after the sign when `pad` is `#"0"` (`-007`) and before it otherwise
(`  -7`). `addRealFixed b d r` writes exactly `d` decimals (`Size` if `d < 0`)
of the exact binary value of `r`, rounding ties to the even digit (`0.125` to
two decimals is `0.12`); the digits come from integer arithmetic, so they are
the same on every compiler and for any `d`. It keeps the sign of negative zero
and writes `nan`, `inf` and `-inf`, which JSON does not accept: test with
`Real.isFinite` first when writing JSON. `addUtf8` raises `Chr` for a surrogate
(0xD800-0xDFFF) or a value above 0x10FFFF.

Editing and search. Positions are byte indices into the live range, and a
position or range outside it raises `Subscript` and changes nothing. `insert`
accepts `pos = length` (append); `indexOfChar` and `indexOfString` accept
`from = length` (nothing found, except the empty string). `mapInPlace`, `appi`
and `foldi` follow `appChars`: they work on the length on entry, so bytes the
callback appends are not visited.

Every append raises `Size` if the result would exceed `CharArray.maxLen`. An
append that is refused leaves the buffer as it was, except the ones that work
piece by piece: `addSeparated` and `addTranslated` (the pieces come from a
callback) and `addBuffer` keep the pieces appended before the refusal.

### Usage snippet

```sml
(* Build a string by appending into a fresh buffer. *)
val s = Buffer.build (fn b =>
  ( Buffer.addString b "Status: "
  ; Buffer.addString b (Int.toString 200)
  ; Buffer.addChar b #"\n" ))
(* s = "Status: 200\n" *)

(* One-shot concatenation. *)
val joined = Buffer.concatWith ", " ["a", "b", "c"]   (* "a, b, c" *)

(* Render a small table with repeats, ints, and line breaks. *)
val report = Buffer.build (fn b =>
  ( Buffer.addLine b "name   score"
  ; Buffer.addChars b #"-" 12; Buffer.addChar b #"\n"
  ; Buffer.addString b "alice  "; Buffer.addInt b 42; Buffer.addChar b #"\n" ))

(* Read back individual bytes / slices. *)
val sliced = Buffer.contentsSlice (let val b = Buffer.empty ()
                                   in Buffer.addString b "abcdef"; b end) 2 3  (* "cde" *)

(* A length-prefixed binary frame: write a placeholder, then back-fill it. *)
val frame = Buffer.empty ()
val () = Buffer.addWord32BE frame 0w0
val () = Buffer.addWord16LE frame 0wxBEEF
val () = Buffer.addString frame "payload"
val () = Buffer.patchWord32BE frame 0 (Word32.fromInt (Buffer.length frame - 4))
val wire = Buffer.toBytes frame               (* 00 00 00 09 ef be "payload" *)

(* JSON-safe numbers and a separated list. *)
val arr = Buffer.build (fn b =>
  ( Buffer.addChar b #"["
  ; Buffer.addSeparated b ", " (Buffer.addIntDec b) [1, ~2, 3]
  ; Buffer.addChar b #"]" ))                  (* "[1, -2, 3]" *)

(* Edit and search in place. *)
val e = Buffer.fromString "Hello, world!"
val () = Buffer.replaceRange e 7 5 "buffer"   (* "Hello, buffer!" *)
val at = Buffer.indexOfString e 0 "buffer"    (* SOME 7 *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
appends strings/chars/ints into a buffer, inspects it with `sub`/`last`/
`contentsSlice`, shrinks it with `truncate`/`clear`, exercises `build`/
`concat`/`concatWith`, then assembles a length-prefixed binary frame, a JSON
fragment and an edited string (output is byte-identical under MLton and
Poly/ML):

```
sml-buffer demo

after initial appends -> Hello, world! 42
length   = 16
capacity = 16

sub b 0           = H
last b            = 2
contentsSlice 7 5 = world

after addLine calls ->
Hello, world! 42
line one
line two

truncate 16: length 35 -> 16, contents = "Hello, world! 42"

clear: isEmpty = true

build result = built[***]=6
concat         = abc
concatWith "," = x,y,z

frame bytes    = 00 00 00 06 01 ef be e2 82 ac
json           = {"delta": -12, "ratio": -0.50, "id": "000042", "ok": true, "note": "say \"hi\""}

after edits    = >> Hello, buffer!
indexOfString  = 10
endsWith "!"   = true
upper+reversed = !REFFUB ,OLLEH
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-buffer
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-buffer/sml-buffer.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-buffer/
  buffer.sig    BUFFER signature
  buffer.sml    Buffer structure (doubling CharArray)
  sources.mlb   ordered source list
  sml-buffer.mlb  public basis
examples/
  demo.sml      build/inspect/shrink, binary frame, text and editing walkthrough
  sources.mlb   MLB entry point for the demo
test/
  harness.sml   shared assertion harness
  test.sml      the suite (386 checks)
  entry.sml     defines main
  main.sml      MLton top-level call
tools/polybuild Poly/ML build wrapper
```

## Tests

386 deterministic checks covering append (char/string/substring/buffer), the
`addChars`/`addInt`/`addLine` helpers, `capacity`/`reserve`/`truncate`,
`last`/`update`/`contentsSlice` with `Subscript` bounds checks,
`appChars`/`foldChars` iteration, length and bounds-checked `sub`,
`clear`/reuse, growth across several doublings (10k appends) and across the
16/32/64 capacity boundaries for every append, and the `concat`/`concatWith`
helpers.

The byte appends are checked against fixed byte vectors for each width and
byte order and against an independent decoder on 200 generated words;
`addUtf8` against the boundary code points of all four encoded lengths and an
independent decoder on every 61st code point; `addRealFixed` against `IntInf`
for every power of two from 2^-1074 to 2^1023, with tie cases and renderings
of 100, 200 and more than 200 characters; the text appends against
`Int.toString`, `StringCvt.padLeft`, `Word8.fmt`, `String.concatWith` and
`String.translate`, including `Int.minInt`. `insert`, `deleteRange`,
`replaceRange`, the searches, `startsWith`/`endsWith`, `reverse`, `mapInPlace`,
`compare` and `equal` are each compared with the same operation on a plain
`string` over every position and range of a sample. A final model test replays
500 operations drawn from a fixed-seed generator on a buffer and on a string
and compares them after every step. Run `make all-tests` to verify identical
output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
