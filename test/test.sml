(* Tests for sml-buffer. *)

structure BufferTests =
struct
  open Harness

  fun run () =
    let
      val () = section "Buffer basics"

      val () = checkInt "empty length is 0" (0, Buffer.length (Buffer.empty ()))
      val () = checkBool "empty isEmpty" (true, Buffer.isEmpty (Buffer.empty ()))

      val () = checkString "single addString"
                 ("hello", Buffer.build (fn b => Buffer.addString b "hello"))

      val () = checkString "addChar sequence"
                 ("abc", Buffer.build (fn b =>
                    (Buffer.addChar b #"a"; Buffer.addChar b #"b"; Buffer.addChar b #"c")))

      val () = checkString "mixed append"
                 ("ab12", Buffer.build (fn b =>
                    (Buffer.addString b "ab"; Buffer.addString b "12")))

      val () = checkString "empty addString is noop"
                 ("xy", Buffer.build (fn b =>
                    (Buffer.addString b "x"; Buffer.addString b ""; Buffer.addString b "y")))

      val () = section "Buffer length / sub"

      val b1 = Buffer.empty ()
      val () = Buffer.addString b1 "abcdef"
      val () = checkInt "length after append" (6, Buffer.length b1)
      val () = check "sub 0" (Buffer.sub b1 0 = #"a")
      val () = check "sub 5" (Buffer.sub b1 5 = #"f")
      val () = checkRaises "sub out of range raises" (fn () => Buffer.sub b1 6)
      val () = checkRaises "sub negative raises" (fn () => Buffer.sub b1 ~1)

      val () = section "Buffer clear / reuse"

      val () = Buffer.clear b1
      val () = checkInt "length after clear" (0, Buffer.length b1)
      val () = Buffer.addString b1 "new"
      val () = checkString "reuse after clear" ("new", Buffer.contents b1)

      val () = section "Buffer growth (large concat)"

      (* 10k single-char appends must equal the expected concatenation and
         exercise several doublings of the backing array. *)
      val n = 10000
      val expected = String.concat (List.tabulate (n, fn _ => "x"))
      val big = Buffer.build (fn b =>
                  let fun loop i = if i >= n then () else (Buffer.addChar b #"x"; loop (i + 1))
                  in loop 0 end)
      val () = checkInt "large length" (n, String.size big)
      val () = checkBool "large content matches" (true, big = expected)

      val () = section "Buffer addBuffer"

      val src = Buffer.empty ()
      val () = Buffer.addString src "world"
      val () = checkString "addBuffer appends source"
                 ("hello world", Buffer.build (fn b =>
                    (Buffer.addString b "hello "; Buffer.addBuffer b src)))
      val () = checkInt "addBuffer leaves source intact" (5, Buffer.length src)

      val () = section "Buffer addSubstring"

      val () = checkString "addSubstring slice"
                 ("cde", Buffer.build (fn b =>
                    Buffer.addSubstring b (Substring.substring ("abcdef", 2, 3))))

      val () = section "Buffer concat helpers"

      val () = checkString "concat" ("abc", Buffer.concat ["a", "b", "c"])
      val () = checkString "concat empty" ("", Buffer.concat [])
      val () = checkString "concatWith" ("a,b,c", Buffer.concatWith "," ["a", "b", "c"])
      val () = checkString "concatWith single" ("a", Buffer.concatWith "," ["a"])
      val () = checkString "concatWith empty" ("", Buffer.concatWith "," [])

      val () = section "Buffer capacity / reserve / truncate"

      val () = checkBool "capacity >= length"
                 (true, Buffer.capacity (Buffer.empty ()) >= 0)
      val () = checkInt "new hint sets capacity >= hint"
                 (100, Int.min (100, Buffer.capacity (Buffer.new 100)))
      val cb = Buffer.empty ()
      val () = Buffer.reserve cb 1000
      val () = checkBool "reserve grows capacity" (true, Buffer.capacity cb >= 1000)
      val () = checkInt "reserve keeps length 0" (0, Buffer.length cb)
      val () = Buffer.addString cb "hello"
      val capBefore = Buffer.capacity cb
      val () = Buffer.reserve cb 4
      val () = checkBool "reserve never shrinks" (true, Buffer.capacity cb = capBefore)

      val tb = Buffer.empty ()
      val () = Buffer.addString tb "abcdefgh"
      val () = Buffer.truncate tb 3
      val () = checkString "truncate to 3" ("abc", Buffer.contents tb)
      val () = Buffer.truncate tb 100
      val () = checkString "truncate beyond length is noop" ("abc", Buffer.contents tb)
      val () = Buffer.truncate tb ~1
      val () = checkInt "truncate negative clears" (0, Buffer.length tb)

      val () = section "Buffer addChars / addInt / addLine"

      val () = checkString "addChars repeats"
                 ("aaaaa", Buffer.build (fn b => Buffer.addChars b #"a" 5))
      val () = checkString "addChars zero is noop"
                 ("", Buffer.build (fn b => Buffer.addChars b #"a" 0))
      val () = checkString "addChars negative is noop"
                 ("x", Buffer.build (fn b => (Buffer.addString b "x"; Buffer.addChars b #"a" ~3)))
      val () = checkString "addInt positive"
                 ("42", Buffer.build (fn b => Buffer.addInt b 42))
      val () = checkString "addInt negative"
                 ("~7", Buffer.build (fn b => Buffer.addInt b ~7))
      val () = checkString "addInt sequence"
                 ("1,2,3", Buffer.build (fn b =>
                    (Buffer.addInt b 1; Buffer.addChar b #","; Buffer.addInt b 2;
                     Buffer.addChar b #","; Buffer.addInt b 3)))
      val () = checkString "addLine appends newline"
                 ("one\ntwo\n", Buffer.build (fn b =>
                    (Buffer.addLine b "one"; Buffer.addLine b "two")))

      val () = section "Buffer last / update / contentsSlice"

      val () = checkBool "last empty is NONE" (true, Buffer.last (Buffer.empty ()) = NONE)
      val lb = Buffer.empty ()
      val () = Buffer.addString lb "abcdef"
      val () = checkBool "last char" (true, Buffer.last lb = SOME #"f")
      val () = Buffer.update lb 0 #"Z"
      val () = checkString "update in place" ("Zbcdef", Buffer.contents lb)
      val () = checkInt "update keeps length" (6, Buffer.length lb)
      val () = checkRaises "update out of range raises" (fn () => Buffer.update lb 6 #"x")
      val () = checkRaises "update negative raises" (fn () => Buffer.update lb ~1 #"x")
      val () = checkString "contentsSlice mid" ("cde", Buffer.contentsSlice lb 2 3)
      val () = checkString "contentsSlice empty len" ("", Buffer.contentsSlice lb 2 0)
      val () = checkString "contentsSlice whole" ("Zbcdef", Buffer.contentsSlice lb 0 6)
      val () = checkRaises "contentsSlice overrun raises" (fn () => Buffer.contentsSlice lb 4 5)
      val () = checkRaises "contentsSlice negative start raises" (fn () => Buffer.contentsSlice lb ~1 2)

      val () = section "Buffer appChars / foldChars"

      val ab = Buffer.empty ()
      val () = Buffer.addString ab "hello"
      val collected = ref []
      val () = Buffer.appChars (fn c => collected := c :: !collected) ab
      val () = checkString "appChars visits in order"
                 ("hello", String.implode (List.rev (!collected)))
      val () = checkInt "foldChars counts" (5, Buffer.foldChars (fn (_, a) => a + 1) 0 ab)
      val () = checkString "foldChars reverse"
                 ("olleh", String.implode (Buffer.foldChars (fn (c, a) => c :: a) [] ab))
      val () = checkInt "foldChars empty" (0, Buffer.foldChars (fn (_, a) => a + 1) 0 (Buffer.empty ()))

      val () = section "Buffer self-append and mutation during traversal"

      val sb = Buffer.empty ()
      val () = Buffer.addBuffer sb sb
      val () = checkString "addBuffer empty to itself" ("", Buffer.contents sb)
      val () = Buffer.addString sb "0123456789"
      val () = Buffer.addBuffer sb sb   (* 20 bytes: grows past the first array *)
      val () = checkString "addBuffer to itself doubles the contents"
                 ("01234567890123456789", Buffer.contents sb)

      (* The guard keeps a regression from looping forever. *)
      exception Runaway
      fun guarded visits = (visits := !visits + 1; if !visits > 100 then raise Runaway else ())
      fun holding s = let val b = Buffer.empty () in Buffer.addString b s; b end

      val mb = holding "ab"
      val visits = ref 0
      val () = Buffer.appChars (fn c => (guarded visits; Buffer.addChar mb c)) mb
               handle Runaway => ()
      val () = checkInt "appChars does not visit appended bytes" (2, !visits)
      val () = checkString "appChars callback may append" ("abab", Buffer.contents mb)

      val fb = holding "ab"
      val visits = ref 0
      val seen = Buffer.foldChars
                   (fn (c, a) => (guarded visits; Buffer.addChar fb #"z"; c :: a)) [] fb
                 handle Runaway => []
      val () = checkString "foldChars does not visit appended bytes"
                 ("ba", String.implode seen)
      val () = checkString "foldChars callback may append" ("abzz", Buffer.contents fb)

      val cb = holding "abc"
      val visits = ref 0
      val () = Buffer.appChars (fn _ => (guarded visits; Buffer.clear cb)) cb
      val () = checkInt "appChars stops when the buffer is cleared" (1, !visits)

      val () = section "Buffer sizes near the int limit"

      val maxInt = valOf Int.maxInt
      fun raises isExpected thunk = (ignore (thunk ()); false) handle e => isExpected e
      val subscript = raises (fn Subscript => true | _ => false)
      val tooBig = raises (fn Size => true | _ => false)
      val () = check "contentsSlice huge length raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice lb 1 2147483647))
      val () = check "contentsSlice maxInt length raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice lb 1 maxInt))
      val () = check "contentsSlice maxInt start raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice lb maxInt 1))
      val () = checkString "contentsSlice at the end is empty" ("", Buffer.contentsSlice lb 6 0)
      val () = check "contentsSlice past the end raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice lb 7 0))
      val () = check "addChars beyond maxLen raises Size"
                 (tooBig (fn () => Buffer.addChars lb #"x" maxInt))
      val () = checkString "a refused append leaves the buffer intact"
                 ("Zbcdef", Buffer.contents lb)

      (* ================= suite holes (independent of the newer API) ================= *)

      val () = section "Buffer growth across capacity boundaries"

      (* Polymorphic forms of the checks above, for thunks of any result type. *)
      fun subscript thunk = raises (fn Subscript => true | _ => false) thunk
      fun tooBig thunk = raises (fn Size => true | _ => false) thunk

      (* A reference string of n chars whose content depends on the position. *)
      fun pattern n = CharVector.tabulate (n, fn i => Char.chr (97 + i mod 26))
      fun cat (0, _) = "" | cat (k, s) = s ^ cat (k - 1, s)
      (* Start from `pre` bytes, append with `add`, and compare with the model.
         15/17 straddle the first array, 31/33 and 63/65 the next two. *)
      val sizes = [0, 1, 15, 16, 17, 31, 32, 33, 63, 64, 65, 200]
      fun growsRight add =
        List.all (fn pre =>
          List.all (fn n =>
            let
              val b = holding (pattern pre)
              val () = add b (pattern n)
            in
              Buffer.contents b = pattern pre ^ pattern n
              andalso Buffer.length b = pre + n
              andalso Buffer.capacity b >= Buffer.length b
            end) sizes) sizes
      val () = check "addString across 16/32/64" (growsRight Buffer.addString)
      val () = check "addSubstring across 16/32/64"
                 (growsRight (fn b => fn s =>
                    Buffer.addSubstring b (Substring.substring ("<" ^ s ^ ">", 1, String.size s))))
      val () = check "addBuffer across 16/32/64"
                 (growsRight (fn b => fn s => Buffer.addBuffer b (holding s)))
      val () = check "addChars across 16/32/64"
                 (List.all (fn pre =>
                    List.all (fn n =>
                      let val b = holding (pattern pre)
                      in
                        Buffer.addChars b #"#" n;
                        Buffer.contents b = pattern pre ^ cat (n, "#")
                        andalso Buffer.capacity b >= Buffer.length b
                      end) sizes) sizes)
      val () = checkInt "empty capacity is 16" (16, Buffer.capacity (Buffer.empty ()))
      val gb = Buffer.empty ()
      val () = Buffer.addString gb (pattern 16)
      val () = checkInt "16 bytes fit the first array" (16, Buffer.capacity gb)
      val () = Buffer.addChar gb #"!"
      val () = checkInt "the 17th byte doubles it" (32, Buffer.capacity gb)
      val () = checkString "contents survive the doubling" (pattern 16 ^ "!", Buffer.contents gb)

      val () = section "Buffer new / isEmpty / strict bounds"

      val () = checkBool "isEmpty on a non-empty buffer" (false, Buffer.isEmpty (holding "a"))
      val () = checkBool "isEmpty after clear" (true,
                 let val b = holding "a" in Buffer.clear b; Buffer.isEmpty b end)
      val z0 = Buffer.new 0
      val () = checkInt "new 0 is clamped to 16" (16, Buffer.capacity z0)
      val () = checkInt "new 0 is empty" (0, Buffer.length z0)
      val () = Buffer.addString z0 (pattern 40)
      val () = checkString "new 0 is usable" (pattern 40, Buffer.contents z0)
      val zn = Buffer.new ~5
      val () = checkInt "new ~5 is clamped to 16" (16, Buffer.capacity zn)
      val () = Buffer.addString zn "ok"
      val () = checkString "new ~5 is usable" ("ok", Buffer.contents zn)
      val () = checkInt "new 100 has capacity 100" (100, Buffer.capacity (Buffer.new 100))
      val () = check "capacity >= length after growth"
                 (let val b = holding (pattern 1000)
                  in Buffer.capacity b >= 1000 andalso Buffer.length b = 1000 end)

      val sbuf = holding "abcdef"
      val () = check "sub at length raises Subscript" (subscript (fn () => Buffer.sub sbuf 6))
      val () = check "sub negative raises Subscript" (subscript (fn () => Buffer.sub sbuf ~1))
      val () = check "sub maxInt raises Subscript" (subscript (fn () => Buffer.sub sbuf maxInt))
      val () = check "sub on empty raises Subscript"
                 (subscript (fn () => Buffer.sub (Buffer.empty ()) 0))
      val () = check "update at length raises Subscript"
                 (subscript (fn () => Buffer.update sbuf 6 #"x"))
      val () = check "update negative raises Subscript"
                 (subscript (fn () => Buffer.update sbuf ~1 #"x"))
      val () = check "contentsSlice overrun raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice sbuf 4 5))
      val () = check "contentsSlice negative start raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice sbuf ~1 2))
      val () = check "contentsSlice negative length raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice sbuf 2 ~1))
      val () = check "contentsSlice negative length at 0 raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice sbuf 0 ~6))
      val () = checkString "failed reads and writes leave the buffer intact"
                 ("abcdef", Buffer.contents sbuf)

      val () = section "Buffer truncate then reuse"

      val tr = holding "abcdefgh"
      val trCap = Buffer.capacity tr
      val () = Buffer.truncate tr 3
      val () = check "sub at a truncated index raises Subscript"
                 (subscript (fn () => Buffer.sub tr 3))
      val () = check "update at a truncated index raises Subscript"
                 (subscript (fn () => Buffer.update tr 5 #"x"))
      val () = check "contentsSlice into the truncated part raises Subscript"
                 (subscript (fn () => Buffer.contentsSlice tr 2 2))
      val () = checkBool "last after truncate" (true, Buffer.last tr = SOME #"c")
      val () = checkInt "truncate keeps capacity" (trCap, Buffer.capacity tr)
      val () = Buffer.addString tr "XY"
      val () = checkString "append after truncate overwrites the dropped bytes"
                 ("abcXY", Buffer.contents tr)
      val () = Buffer.truncate tr 0
      val () = checkBool "truncate 0 empties" (true, Buffer.isEmpty tr)
      val () = checkBool "last after truncate 0" (true, Buffer.last tr = NONE)
      val () = Buffer.addString tr (pattern 70)
      val () = checkString "regrow after truncate" (pattern 70, Buffer.contents tr)
      val () = Buffer.truncate tr 70
      val () = checkInt "truncate to the exact length is a no-op" (70, Buffer.length tr)

      (* ================= bytes ================= *)

      val () = section "Buffer bytes"

      fun bytes ws = Word8Vector.fromList ws
      fun built f = Buffer.build f
      val () = checkString "addWord8"
                 ("\000A\255", built (fn b =>
                    (Buffer.addWord8 b 0w0; Buffer.addWord8 b 0wx41; Buffer.addWord8 b 0wxFF)))
      val () = checkString "addBytes" ("\001\002\254", built (fn b =>
                 Buffer.addBytes b (bytes [0w1, 0w2, 0w254])))
      val () = checkString "addBytes empty is a no-op" ("x", built (fn b =>
                 (Buffer.addChar b #"x"; Buffer.addBytes b (bytes []))))
      val bv = bytes [0w10, 0w20, 0w30, 0w40, 0w50]
      val () = checkString "addBytesSlice middle" ("\020\030", built (fn b =>
                 Buffer.addBytesSlice b (Word8VectorSlice.slice (bv, 1, SOME 2))))
      val () = checkString "addBytesSlice to the end" ("\040\050", built (fn b =>
                 Buffer.addBytesSlice b (Word8VectorSlice.slice (bv, 3, NONE))))
      val () = checkString "addBytesSlice empty" ("", built (fn b =>
                 Buffer.addBytesSlice b (Word8VectorSlice.slice (bv, 5, NONE))))
      val all256 = Word8Vector.tabulate (256, Word8.fromInt)
      val () = check "addBytes across growth keeps every byte value"
                 (let val b = holding "0123456789"
                  in
                    Buffer.addBytes b all256;
                    Buffer.length b = 266
                    andalso Buffer.contentsSlice b 10 256 = Byte.bytesToString all256
                  end)

      val () = checkString "addWord16BE" ("\018\052", built (fn b => Buffer.addWord16BE b 0wx1234))
      val () = checkString "addWord16LE" ("\052\018", built (fn b => Buffer.addWord16LE b 0wx1234))
      val () = checkString "addWord16BE ignores the high bits"
                 ("\018\052", built (fn b => Buffer.addWord16BE b 0wxABCD1234))
      val () = checkString "addWord16LE ignores the high bits"
                 ("\052\018", built (fn b => Buffer.addWord16LE b 0wxABCD1234))
      val () = checkString "addWord16 zero and all ones"
                 ("\000\000\255\255", built (fn b =>
                    (Buffer.addWord16BE b 0w0; Buffer.addWord16LE b 0wxFFFF)))
      val () = checkString "addWord32BE" ("\001\002\003\004",
                 built (fn b => Buffer.addWord32BE b 0wx01020304))
      val () = checkString "addWord32LE" ("\004\003\002\001",
                 built (fn b => Buffer.addWord32LE b 0wx01020304))
      val () = checkString "addWord32 zero and all ones"
                 ("\000\000\000\000\255\255\255\255", built (fn b =>
                    (Buffer.addWord32BE b 0w0; Buffer.addWord32LE b 0wxFFFFFFFF)))
      val () = checkString "addWord32BE high bit" ("\128\000\000\001",
                 built (fn b => Buffer.addWord32BE b 0wx80000001))
      val () = checkString "addWord64BE" ("\001\002\003\004\005\006\007\008",
                 built (fn b => Buffer.addWord64BE b 0wx0102030405060708))
      val () = checkString "addWord64LE" ("\008\007\006\005\004\003\002\001",
                 built (fn b => Buffer.addWord64LE b 0wx0102030405060708))
      val () = checkString "addWord64 zero and all ones"
                 ("\000\000\000\000\000\000\000\000\255\255\255\255\255\255\255\255",
                  built (fn b =>
                    (Buffer.addWord64BE b 0w0; Buffer.addWord64LE b 0wxFFFFFFFFFFFFFFFF)))
      val () = checkString "addWord64BE high bit" ("\128\000\000\000\000\000\000\001",
                 built (fn b => Buffer.addWord64BE b 0wx8000000000000001))

      (* Round trip against an independent decoder, over values from a fixed
         32-bit LCG (Word32 arithmetic wraps the same way on both compilers). *)
      fun lcg (w : Word32.word) = w * 0w1664525 + 0w1013904223
      fun decodeBE32 s =
        CharVector.foldl (fn (c, a) => Word32.orb (Word32.<< (a, 0w8), Word32.fromInt (Char.ord c)))
                         0w0 s
      fun decodeBE64 s =
        CharVector.foldl (fn (c, a) => Word64.orb (Word64.<< (a, 0w8), Word64.fromInt (Char.ord c)))
                         0w0 s
      fun revString s = String.implode (List.rev (String.explode s))
      fun roundTrips (0, _) = true
        | roundTrips (k, w) =
            let
              val w64 = Word64.orb (Word64.<< (Word64.fromLarge (Word32.toLarge w), 0w32),
                                    Word64.fromLarge (Word32.toLarge (lcg w)))
              val w16 = Word.fromLarge (Word32.toLarge (Word32.andb (w, 0wxFFFF)))
              val be32 = built (fn b => Buffer.addWord32BE b w)
              val le32 = built (fn b => Buffer.addWord32LE b w)
              val be64 = built (fn b => Buffer.addWord64BE b w64)
              val le64 = built (fn b => Buffer.addWord64LE b w64)
              val be16 = built (fn b => Buffer.addWord16BE b w16)
              val le16 = built (fn b => Buffer.addWord16LE b w16)
            in
              String.size be32 = 4 andalso decodeBE32 be32 = w
              andalso le32 = revString be32
              andalso String.size be64 = 8 andalso decodeBE64 be64 = w64
              andalso le64 = revString be64
              andalso String.size be16 = 2
              andalso decodeBE32 be16 = Word32.andb (w, 0wxFFFF)
              andalso le16 = revString be16
              andalso roundTrips (k - 1, lcg (lcg w))
            end
      val () = check "200 random words round-trip at every width and byte order"
                 (roundTrips (200, 0w2463534242))

      val () = section "Buffer toBytes / fromBytes"

      val () = check "toBytes (fromBytes v) = v for every byte value"
                 (Buffer.toBytes (Buffer.fromBytes all256) = all256)
      val () = check "toBytes of an empty buffer"
                 (Word8Vector.length (Buffer.toBytes (Buffer.empty ())) = 0)
      val () = checkInt "fromBytes of an empty vector" (0, Buffer.length (Buffer.fromBytes (bytes [])))
      val () = checkString "fromBytes contents" ("Hi!", Buffer.contents (Buffer.fromBytes (bytes [0wx48, 0wx69, 0wx21])))
      val () = check "toBytes sees only the live bytes"
                 (let val b = holding "abcdef"
                  in Buffer.truncate b 2; Buffer.toBytes b = bytes [0wx61, 0wx62] end)
      val () = checkString "a fromBytes buffer can grow" ("Hi!!",
                 let val b = Buffer.fromBytes (bytes [0wx48, 0wx69, 0wx21])
                 in Buffer.addChar b #"!"; Buffer.contents b end)
      val () = check "fromBytes (toBytes b) has the same contents"
                 (Buffer.contents (Buffer.fromBytes (Buffer.toBytes (holding (pattern 77)))) = pattern 77)

      val () = section "Buffer patchWord32"

      val pb = holding "....abcd"
      val () = Buffer.patchWord32BE pb 0 0wx01020304
      val () = checkString "patchWord32BE at 0" ("\001\002\003\004abcd", Buffer.contents pb)
      val () = Buffer.patchWord32LE pb 4 0wx01020304
      val () = checkString "patchWord32LE at the last valid position"
                 ("\001\002\003\004\004\003\002\001", Buffer.contents pb)
      val () = checkInt "patch keeps the length" (8, Buffer.length pb)
      val () = check "patchWord32BE one past the last position raises Subscript"
                 (subscript (fn () => Buffer.patchWord32BE pb 5 0w0))
      val () = check "patchWord32LE at length raises Subscript"
                 (subscript (fn () => Buffer.patchWord32LE pb 8 0w0))
      val () = check "patchWord32BE negative raises Subscript"
                 (subscript (fn () => Buffer.patchWord32BE pb ~1 0w0))
      (* Read through a ref: Poly/ML 5.7.1 on x86-64 fails with "InternalError:
         int32Signed" when maxInt is compiled into this call as a constant. *)
      val maxIntCell = ref maxInt
      val () = check "patchWord32LE maxInt raises Subscript"
                 (subscript (fn () => Buffer.patchWord32LE pb (!maxIntCell) 0w0))
      val () = check "patchWord32BE on a 3-byte buffer raises Subscript"
                 (subscript (fn () => Buffer.patchWord32BE (holding "abc") 0 0w0))
      val () = check "patchWord32BE on an empty buffer raises Subscript"
                 (subscript (fn () => Buffer.patchWord32BE (Buffer.empty ()) 0 0w0))
      val () = check "patch cannot reach truncated bytes"
                 (let val b = holding "abcdefgh"
                  in Buffer.truncate b 6; subscript (fn () => Buffer.patchWord32BE b 3 0w0) end)
      val () = checkString "a refused patch writes nothing"
                 ("\001\002\003\004\004\003\002\001", Buffer.contents pb)
      val () = checkString "back-filled length prefix"
                 ("\000\000\000\005hello", built (fn b =>
                    (Buffer.addWord32BE b 0w0;
                     Buffer.addString b "hello";
                     Buffer.patchWord32BE b 0 (Word32.fromInt (Buffer.length b - 4)))))

      (* ================= text ================= *)

      val () = section "Buffer addBool / addIntDec / addIntFmt"

      val () = checkString "addBool" ("true,false", built (fn b =>
                 (Buffer.addBool b true; Buffer.addChar b #","; Buffer.addBool b false)))
      fun dec i = built (fn b => Buffer.addIntDec b i)
      val () = checkString "addIntDec zero" ("0", dec 0)
      val () = checkString "addIntDec positive" ("42", dec 42)
      val () = checkString "addIntDec negative uses -" ("-7", dec ~7)
      val () = checkString "addIntDec 2^31-1" ("2147483647", dec 2147483647)
      val () = checkString "addIntDec -2^31" ("-2147483648", dec (~2147483647 - 1))
      (* Int.minInt differs between the compilers, so check it by reading it back. *)
      val minInt = valOf Int.minInt
      val minDec = dec minInt
      val () = check "addIntDec minInt starts with - and has no ~"
                 (String.sub (minDec, 0) = #"-" andalso not (Char.contains minDec #"~"))
      val () = check "addIntDec minInt reads back"
                 (Int.fromString ("~" ^ String.extract (minDec, 1, NONE)) = SOME minInt)
      val () = check "addIntDec maxInt reads back" (Int.fromString (dec maxInt) = SOME maxInt)
      val () = check "addIntDec agrees with Int.toString on 400 values"
                 (List.all (fn i =>
                    dec i = String.map (fn #"~" => #"-" | c => c) (Int.toString i))
                    (List.tabulate (400, fn k => (k - 200) * 7919)))
      fun fmt r i = built (fn b => Buffer.addIntFmt b r i)
      val () = checkString "addIntFmt HEX" ("FF", fmt StringCvt.HEX 255)
      val () = checkString "addIntFmt HEX negative" ("-FF", fmt StringCvt.HEX ~255)
      val () = checkString "addIntFmt BIN" ("101", fmt StringCvt.BIN 5)
      val () = checkString "addIntFmt BIN negative" ("-101", fmt StringCvt.BIN ~5)
      val () = checkString "addIntFmt OCT" ("10", fmt StringCvt.OCT 8)
      val () = checkString "addIntFmt DEC negative" ("-10", fmt StringCvt.DEC ~10)
      val () = checkString "addIntFmt zero" ("0", fmt StringCvt.HEX 0)
      val () = checkString "addIntFmt HEX 2^31-1" ("7FFFFFFF", fmt StringCvt.HEX 2147483647)
      val () = checkString "addIntFmt HEX -2^31" ("-80000000", fmt StringCvt.HEX (~2147483647 - 1))
      val () = check "addIntFmt HEX minInt reads back"
                 (let val s = fmt StringCvt.HEX minInt
                  in String.sub (s, 0) = #"-"
                     andalso StringCvt.scanString (Int.scan StringCvt.HEX)
                               ("~" ^ String.extract (s, 1, NONE)) = SOME minInt
                  end)

      val () = section "Buffer addIntPadded / addHexByte"

      fun padded (w, p) i = built (fn b => Buffer.addIntPadded b { width = w, pad = p } i)
      val () = checkString "addIntPadded spaces" ("   42", padded (5, #" ") 42)
      val () = checkString "addIntPadded spaces, negative" ("   -7", padded (5, #" ") ~7)
      val () = checkString "addIntPadded zeros" ("00042", padded (5, #"0") 42)
      val () = checkString "addIntPadded zeros, negative: sign first" ("-0007", padded (5, #"0") ~7)
      val () = checkString "addIntPadded other pad char" ("***-7", padded (5, #"*") ~7)
      val () = checkString "addIntPadded exact width" ("12345", padded (5, #"0") 12345)
      val () = checkString "addIntPadded exact width, negative" ("-1234", padded (5, #"0") ~1234)
      val () = checkString "addIntPadded width smaller than the rendering" ("12345", padded (2, #"0") 12345)
      val () = checkString "addIntPadded width smaller, negative" ("-12345", padded (3, #" ") ~12345)
      val () = checkString "addIntPadded width 0" ("7", padded (0, #"0") 7)
      val () = checkString "addIntPadded negative width" ("-7", padded (~3, #"0") ~7)
      val () = checkString "addIntPadded minInt width" ("0", padded (minInt, #" ") 0)
      val () = checkString "addIntPadded zero" ("000", padded (3, #"0") 0)
      val () = checkString "addIntPadded -2^31, zeros" ("-0002147483648", padded (14, #"0") (~2147483647 - 1))
      val () = check "addIntPadded minInt reads back"
                 (let val s = padded (30, #" ") minInt
                      val digits = String.extract (s, 30 - String.size (Int.toString minInt) + 1, NONE)
                  in String.size s = 30 andalso Int.fromString ("~" ^ digits) = SOME minInt end)
      val () = check "addIntPadded agrees with StringCvt.padLeft"
                 (List.all (fn i =>
                    List.all (fn w =>
                      padded (w, #" ") i
                      = StringCvt.padLeft #" " w (String.map (fn #"~" => #"-" | c => c) (Int.toString i)))
                      [0, 1, 2, 3, 6, 7, 12])
                    [0, 5, ~5, 123456, ~123456, 99, ~100])
      val ipb = holding "keep"
      val () = check "addIntPadded with width maxInt raises Size"
                 (tooBig (fn () => Buffer.addIntPadded ipb { width = maxInt, pad = #"0" } ~1))
      val () = checkString "a refused addIntPadded writes nothing" ("keep", Buffer.contents ipb)

      fun hexb w = built (fn b => Buffer.addHexByte b w)
      val () = checkString "addHexByte 00" ("00", hexb 0w0)
      val () = checkString "addHexByte 0f" ("0f", hexb 0wx0F)
      val () = checkString "addHexByte ab is lower case" ("ab", hexb 0wxAB)
      val () = checkString "addHexByte ff" ("ff", hexb 0wxFF)
      val () = check "addHexByte agrees with Word8.fmt for all 256 bytes"
                 (List.all (fn i =>
                    hexb (Word8.fromInt i)
                    = String.map Char.toLower
                        (StringCvt.padLeft #"0" 2 (Word8.fmt StringCvt.HEX (Word8.fromInt i))))
                    (List.tabulate (256, fn i => i)))

      val () = section "Buffer addRealFixed"

      fun fixed d r = built (fn b => Buffer.addRealFixed b d r)
      val () = checkString "addRealFixed 2 decimals" ("3.14", fixed 2 3.14159)
      val () = checkString "addRealFixed negative uses -" ("-3.14", fixed 2 ~3.14159)
      val () = checkString "addRealFixed pads with zeros" ("1.500", fixed 3 1.5)
      val () = checkString "addRealFixed 0 decimals has no point" ("2", fixed 0 2.0)
      val () = checkString "addRealFixed 0 decimals rounds" ("3", fixed 0 2.75)
      val () = checkString "addRealFixed zero" ("0.0", fixed 1 0.0)
      val () = checkString "addRealFixed negative zero keeps its sign" ("-0.0", fixed 1 (~0.0))
      val () = checkString "addRealFixed negative rounding to zero keeps its sign"
                 ("-0.0", fixed 1 ~0.001)
      val () = checkString "addRealFixed one third" ("0.3333", fixed 4 (1.0 / 3.0))
      val () = checkString "addRealFixed large" ("1234567.89", fixed 2 1234567.891)
      val () = checkString "addRealFixed carries" ("10.00", fixed 2 9.999)
      val () = checkString "addRealFixed small" ("0.000001", fixed 6 0.000001)
      val () = checkString "addRealFixed inf" ("inf", fixed 2 Real.posInf)
      val () = checkString "addRealFixed -inf" ("-inf", fixed 2 Real.negInf)
      val () = checkString "addRealFixed nan" ("nan", fixed 2 (0.0 / 0.0))
      val () = check "addRealFixed negative decimals raises Size"
                 (tooBig (fn () => fixed ~1 1.0))
      val () = check "addRealFixed exact values read back"
                 (List.all (fn r => Real.== (valOf (Real.fromString
                              (String.map (fn #"-" => #"~" | c => c) (fixed 3 r))), r))
                    [0.5, ~0.5, 0.125, ~1024.25, 100.0, ~0.375, 65535.875])

      val () = section "Buffer addRealFixed: exact digits at any length"

      (* Ties go to the even digit, on the exact binary value. *)
      val () = checkString "addRealFixed tie 0.125 -> 0.12" ("0.12", fixed 2 0.125)
      val () = checkString "addRealFixed tie 0.375 -> 0.38" ("0.38", fixed 2 0.375)
      val () = checkString "addRealFixed tie 0.25 -> 0.2" ("0.2", fixed 1 0.25)
      val () = checkString "addRealFixed tie 0.75 -> 0.8" ("0.8", fixed 1 0.75)
      val () = checkString "addRealFixed tie 0.5 -> 0" ("0", fixed 0 0.5)
      val () = checkString "addRealFixed tie 1.5 -> 2" ("2", fixed 0 1.5)
      val () = checkString "addRealFixed tie 2.5 -> 2" ("2", fixed 0 2.5)
      val () = checkString "addRealFixed tie -2.5 -> -2" ("-2", fixed 0 ~2.5)
      val () = checkString "addRealFixed tie -0.5 -> -0" ("-0", fixed 0 ~0.5)
      val () = checkString "addRealFixed just above a tie rounds up" ("0.13", fixed 2 0.1250001)
      val () = checkString "addRealFixed 0.1 is not exactly a tenth"
                 ("0.10000000000000000555", fixed 20 0.1)
      val () = checkString "addRealFixed zero with no decimals" ("0", fixed 0 0.0)
      val () = checkString "addRealFixed zero with many decimals"
                 ("0." ^ cat (250, "0"), fixed 250 0.0)

      (* Renderings of exactly 100 and 200 chars, and more than 200 decimals. *)
      val () = checkString "addRealFixed 98 decimals is 100 chars" ("1." ^ cat (98, "0"), fixed 98 1.0)
      val () = checkString "addRealFixed 198 decimals is 200 chars" ("1." ^ cat (198, "0"), fixed 198 1.0)
      val () = checkString "addRealFixed 201 decimals" ("1." ^ cat (201, "0"), fixed 201 1.0)
      val () = checkString "addRealFixed 1000 decimals, negative"
                 ("-2.5" ^ cat (999, "0"), fixed 1000 ~2.5)
      val () = checkInt "addRealFixed 1e98 with 1 decimal is 101 chars" (101,
                 String.size (fixed 1 1e98) + 1)
      val () = checkBool "addRealFixed 1e98 keeps its last decimal" (true,
                 String.isSuffix ".0" (fixed 1 1e98))
      val () = checkBool "addRealFixed -1.25e96 keeps both decimals" (true,
                 String.isSuffix ".00" (fixed 2 ~1.25e96) andalso String.size (fixed 2 ~1.25e96) = 101)

      (* Independent references. 2^k is an integer whose digits IntInf gives
         directly; 2^-k = 5^k / 10^k, so its k decimals are the digits of 5^k. *)
      fun big n = IntInf.fromInt n
      fun twoTo k = if k = 0 then 1.0 else 2.0 * twoTo (k - 1)
      fun halfTo k = if k = 0 then 1.0 else 0.5 * halfTo (k - 1)
      val ks = List.tabulate (1024, fn k => k)
      val () = check "addRealFixed 2^k for k = 0..1023 agrees with IntInf"
                 (List.all (fn k =>
                    fixed 1 (twoTo k) = IntInf.toString (IntInf.pow (big 2, k)) ^ ".0"
                    andalso fixed 0 (~ (twoTo k)) = "-" ^ IntInf.toString (IntInf.pow (big 2, k)))
                    ks)
      val () = check "addRealFixed 2^-k with k decimals for k = 1..1074 agrees with 5^k"
                 (List.all (fn k =>
                    fixed k (halfTo k)
                    = "0." ^ StringCvt.padLeft #"0" k (IntInf.toString (IntInf.pow (big 5, k))))
                    (List.tabulate (1074, fn k => k + 1)))
      val () = check "addRealFixed pads exact values with zeros beyond their last digit"
                 (List.all (fn k =>
                    fixed (k + 7) (halfTo k)
                    = "0." ^ StringCvt.padLeft #"0" k (IntInf.toString (IntInf.pow (big 5, k))) ^ "0000000")
                    [1, 2, 52, 53, 99, 199, 1022, 1023, 1074])
      val () = check "addRealFixed of the largest real agrees with 2^1024 - 2^971"
                 (fixed 0 Real.maxFinite
                  = IntInf.toString (IntInf.pow (big 2, 1024) - IntInf.pow (big 2, 971)))
      val () = checkString "addRealFixed of the smallest real rounds to zero" ("0.000", fixed 3 Real.minPos)
      (* m / 8 for whole m has at most three decimals, so 3 decimals are exact:
         compare with integer arithmetic on m. *)
      val () = check "addRealFixed eighths agree with integer arithmetic"
                 (List.all (fn m =>
                    fixed 3 (Real.fromInt m / 8.0)
                    = Int.toString (m div 8) ^ "."
                      ^ StringCvt.padLeft #"0" 3 (Int.toString (m mod 8 * 125)))
                    (List.tabulate (2000, fn i => i * 37)))
      val () = check "addRealFixed with maxInt decimals raises Size"
                 (tooBig (fn () => fixed maxInt 1.0))
      val rfb = holding "keep"
      val () = check "a refused addRealFixed writes nothing"
                 (tooBig (fn () => Buffer.addRealFixed rfb maxInt ~1.5)
                  andalso Buffer.contents rfb = "keep")

      val () = section "Buffer addUtf8"

      fun utf8 cp = built (fn b => Buffer.addUtf8 b cp)
      val () = checkString "addUtf8 U+0000" ("\000", utf8 0w0)
      val () = checkString "addUtf8 U+0024" ("$", utf8 0wx24)
      val () = checkString "addUtf8 U+007F" ("\127", utf8 0wx7F)
      val () = checkString "addUtf8 U+0080" ("\194\128", utf8 0wx80)
      val () = checkString "addUtf8 U+00A2" ("\194\162", utf8 0wxA2)
      val () = checkString "addUtf8 U+07FF" ("\223\191", utf8 0wx7FF)
      val () = checkString "addUtf8 U+0800" ("\224\160\128", utf8 0wx800)
      val () = checkString "addUtf8 U+20AC" ("\226\130\172", utf8 0wx20AC)
      val () = checkString "addUtf8 U+D7FF" ("\237\159\191", utf8 0wxD7FF)
      val () = checkString "addUtf8 U+E000" ("\238\128\128", utf8 0wxE000)
      val () = checkString "addUtf8 U+FFFF" ("\239\191\191", utf8 0wxFFFF)
      val () = checkString "addUtf8 U+10000" ("\240\144\128\128", utf8 0wx10000)
      val () = checkString "addUtf8 U+10348" ("\240\144\141\136", utf8 0wx10348)
      val () = checkString "addUtf8 U+10FFFF" ("\244\143\191\191", utf8 0wx10FFFF)
      fun chr thunk = raises (fn Chr => true | _ => false) thunk
      val () = check "addUtf8 U+D800 raises Chr" (chr (fn () => utf8 0wxD800))
      val () = check "addUtf8 U+DBFF raises Chr" (chr (fn () => utf8 0wxDBFF))
      val () = check "addUtf8 U+DFFF raises Chr" (chr (fn () => utf8 0wxDFFF))
      val () = check "addUtf8 0x110000 raises Chr" (chr (fn () => utf8 0wx110000))
      val () = check "addUtf8 0x7FFFFFFF raises Chr" (chr (fn () => utf8 0wx7FFFFFFF))
      val ub = holding "keep"
      val () = check "a refused addUtf8 appends nothing"
                 (chr (fn () => Buffer.addUtf8 ub 0wxD800)
                  andalso chr (fn () => Buffer.addUtf8 ub 0wx110000)
                  andalso Buffer.contents ub = "keep")
      (* Independent decoder: lead byte gives the length, continuation bytes
         must be 10xxxxxx, and the result must not be an overlong form. *)
      fun decodeUtf8 s =
        let
          fun byteAt i = Word.fromInt (Char.ord (String.sub (s, i)))
          val n = String.size s
          val lead = byteAt 0
          val (need, init, least) =
            if lead < 0wx80 then (1, lead, 0w0)
            else if Word.andb (lead, 0wxE0) = 0wxC0 then (2, Word.andb (lead, 0wx1F), 0wx80)
            else if Word.andb (lead, 0wxF0) = 0wxE0 then (3, Word.andb (lead, 0wx0F), 0wx800)
            else if Word.andb (lead, 0wxF8) = 0wxF0 then (4, Word.andb (lead, 0wx07), 0wx10000)
            else (0, 0w0, 0w0)
          fun loop (i, acc) =
            if i >= n then SOME acc
            else if Word.andb (byteAt i, 0wxC0) <> 0wx80 then NONE
            else loop (i + 1, Word.orb (Word.<< (acc, 0w6), Word.andb (byteAt i, 0wx3F)))
        in
          if need <> n then NONE
          else case loop (1, init) of
                   SOME cp => if cp >= least then SOME cp else NONE
                 | NONE => NONE
        end
      fun utf8RoundTrips cp =
        cp > 0wx10FFFF
        orelse ((if cp >= 0wxD800 andalso cp <= 0wxDFFF then true
                 else decodeUtf8 (utf8 cp) = SOME cp)
                andalso utf8RoundTrips (cp + 0w61))
      val () = check "addUtf8 round-trips through an independent decoder" (utf8RoundTrips 0w0)
      val () = checkString "addUtf8 sequence" ("a\195\169\226\130\172", built (fn b =>
                 List.app (Buffer.addUtf8 b) [0wx61, 0wxE9, 0wx20AC]))

      val () = section "Buffer addList / addSeparated / addTranslated"

      val () = checkString "addList" ("abc", built (fn b => Buffer.addList b [#"a", #"b", #"c"]))
      val () = checkString "addList empty" ("", built (fn b => Buffer.addList b []))
      val () = checkString "addList across growth" (pattern 50,
                 built (fn b => Buffer.addList b (String.explode (pattern 50))))
      fun sep s xs = built (fn b => Buffer.addSeparated b s (Buffer.addIntDec b) xs)
      val () = checkString "addSeparated" ("1, -2, 3", sep ", " [1, ~2, 3])
      val () = checkString "addSeparated single" ("1", sep ", " [1])
      val () = checkString "addSeparated empty list" ("", sep ", " [])
      val () = checkString "addSeparated empty separator" ("123", sep "" [1, 2, 3])
      val () = checkString "addSeparated with empty elements" ("||", built (fn b =>
                 Buffer.addSeparated b "|" (Buffer.addString b) ["", "", ""]))
      val () = check "addSeparated agrees with String.concatWith"
                 (List.all (fn xs =>
                    built (fn b => Buffer.addSeparated b "--" (Buffer.addString b) xs)
                    = String.concatWith "--" xs)
                    [[], ["a"], ["a", "b"], ["", "x", ""], [pattern 30, pattern 40, "z"]])
      val () = checkString "addSeparated keeps what was there" ("[1,2]", built (fn b =>
                 (Buffer.addChar b #"[";
                  Buffer.addSeparated b "," (Buffer.addIntDec b) [1, 2];
                  Buffer.addChar b #"]")))
      fun esc #"\"" = "\\\"" | esc #"\\" = "\\\\" | esc #"\n" = "\\n" | esc c = String.str c
      val () = checkString "addTranslated escapes" ("say \\\"hi\\\"\\n",
                 built (fn b => Buffer.addTranslated b esc "say \"hi\"\n"))
      val () = checkString "addTranslated empty" ("", built (fn b => Buffer.addTranslated b esc ""))
      val () = checkString "addTranslated can drop chars" ("ac",
                 built (fn b => Buffer.addTranslated b (fn #"b" => "" | c => String.str c) "abbc"))
      val () = check "addTranslated agrees with String.translate"
                 (List.all (fn s => built (fn b => Buffer.addTranslated b esc s) = String.translate esc s)
                    ["", "plain", "\"\"\"", "a\\b\nc", pattern 100])

      (* ================= construction and comparison ================= *)

      val () = section "Buffer fromString / clone / equal / compare"

      val () = checkString "fromString" ("hello", Buffer.contents (Buffer.fromString "hello"))
      val () = checkInt "fromString empty" (0, Buffer.length (Buffer.fromString ""))
      val () = checkString "fromString long" (pattern 300, Buffer.contents (Buffer.fromString (pattern 300)))
      val () = checkString "a fromString buffer can grow" ("hello!",
                 let val b = Buffer.fromString "hello" in Buffer.addChar b #"!"; Buffer.contents b end)
      val orig = holding "original"
      val copy = Buffer.clone orig
      val () = checkString "clone has the same contents" ("original", Buffer.contents copy)
      val () = Buffer.update copy 0 #"O"
      val () = Buffer.addString copy "+more"
      val () = checkString "changing the clone leaves the source" ("original", Buffer.contents orig)
      val () = Buffer.clear orig
      val () = checkString "changing the source leaves the clone" ("Original+more", Buffer.contents copy)
      val () = checkInt "clone of an empty buffer" (0, Buffer.length (Buffer.clone (Buffer.empty ())))
      val () = check "clone copies only the live bytes"
                 (let val b = holding (pattern 90)
                      val () = Buffer.truncate b 5
                      val c = Buffer.clone b
                  in Buffer.contents c = "abcde" andalso Buffer.capacity c >= 5 end)
      val () = check "clone of a long buffer"
                 (Buffer.contents (Buffer.clone (holding (pattern 500))) = pattern 500)

      val words = ["", "a", "aa", "ab", "b", "abc", "abd", "\000", "a\000", "\255", "Z", pattern 40]
      val () = check "compare agrees with String.compare on every pair"
                 (List.all (fn x => List.all (fn y =>
                    Buffer.compare (holding x, holding y) = String.compare (x, y)) words) words)
      val () = check "equal agrees with string equality on every pair"
                 (List.all (fn x => List.all (fn y =>
                    Buffer.equal (holding x, holding y) = (x = y)) words) words)
      val e1 = holding "same"
      val e2 = Buffer.new 500
      val () = Buffer.addString e2 "same"
      val () = checkBool "equal ignores capacity" (true, Buffer.equal (e1, e2))
      val () = checkBool "a buffer equals itself" (true, Buffer.equal (e1, e1))
      val () = check "compare of a buffer with itself" (Buffer.compare (e1, e1) = EQUAL)
      val () = Buffer.addString e2 "X"
      val () = Buffer.truncate e2 4
      val () = checkBool "equal ignores truncated bytes" (true, Buffer.equal (e1, e2))
      val () = check "compare ignores truncated bytes" (Buffer.compare (e1, e2) = EQUAL)
      val () = checkBool "two empty buffers are equal" (true, Buffer.equal (Buffer.empty (), Buffer.new 99))

      (* ================= editing ================= *)

      val () = section "Buffer insert / deleteRange / replaceRange"

      (* The same operations on a plain string. *)
      fun sReplace (s, start, count, t) =
        String.substring (s, 0, start) ^ t ^ String.extract (s, start + count, NONE)
      val base = "abcdefgh"
      val pieces = ["", "X", "XY", "0123456789", pattern 45]
      fun upto n = List.tabulate (n + 1, fn i => i)
      val () = check "insert at every position agrees with the string model"
                 (List.all (fn t => List.all (fn pos =>
                    let val b = holding base
                    in Buffer.insert b pos t; Buffer.contents b = sReplace (base, pos, 0, t) end)
                    (upto 8)) pieces)
      val () = check "deleteRange of every range agrees with the string model"
                 (List.all (fn start => List.all (fn count =>
                    let val b = holding base
                    in Buffer.deleteRange b start count;
                       Buffer.contents b = sReplace (base, start, count, "")
                       andalso Buffer.length b = 8 - count
                    end) (upto (8 - start))) (upto 8))
      val () = check "replaceRange of every range agrees with the string model"
                 (List.all (fn t => List.all (fn start => List.all (fn count =>
                    let val b = holding base
                    in Buffer.replaceRange b start count t;
                       Buffer.contents b = sReplace (base, start, count, t)
                       andalso Buffer.length b = 8 - count + String.size t
                       andalso Buffer.capacity b >= Buffer.length b
                    end) (upto (8 - start))) (upto 8)) pieces)
      val () = checkString "insert in the middle" ("abXYcd",
                 let val b = holding "abcd" in Buffer.insert b 2 "XY"; Buffer.contents b end)
      val () = checkString "insert into an empty buffer" ("x",
                 let val b = Buffer.empty () in Buffer.insert b 0 "x"; Buffer.contents b end)
      val () = checkString "insert at the end appends" ("abcd!",
                 let val b = holding "abcd" in Buffer.insert b 4 "!"; Buffer.contents b end)
      val () = checkString "insert into a full first array" ("0" ^ pattern 16,
                 let val b = holding (pattern 16) in Buffer.insert b 0 "0"; Buffer.contents b end)
      val () = checkString "deleteRange in the middle" ("ad",
                 let val b = holding "abcd" in Buffer.deleteRange b 1 2; Buffer.contents b end)
      val () = checkString "deleteRange everything" ("",
                 let val b = holding "abcd" in Buffer.deleteRange b 0 4; Buffer.contents b end)
      val () = checkString "replaceRange shorter" ("a-d",
                 let val b = holding "abcd" in Buffer.replaceRange b 1 2 "-"; Buffer.contents b end)
      val () = checkString "replaceRange longer" ("a----d",
                 let val b = holding "abcd" in Buffer.replaceRange b 1 2 "----"; Buffer.contents b end)
      val () = checkString "replaceRange same size" ("aXYd",
                 let val b = holding "abcd" in Buffer.replaceRange b 1 2 "XY"; Buffer.contents b end)
      val () = check "deleteRange keeps capacity"
                 (let val b = holding (pattern 100)
                      val c = Buffer.capacity b
                  in Buffer.deleteRange b 0 90; Buffer.capacity b = c end)

      val eb = holding "abcd"
      val () = check "insert negative raises Subscript" (subscript (fn () => Buffer.insert eb ~1 "x"))
      val () = check "insert past length raises Subscript" (subscript (fn () => Buffer.insert eb 5 "x"))
      val () = check "insert of nothing past length raises Subscript" (subscript (fn () => Buffer.insert eb 5 ""))
      val () = check "insert at maxInt raises Subscript" (subscript (fn () => Buffer.insert eb maxInt "x"))
      val () = check "deleteRange negative start raises Subscript" (subscript (fn () => Buffer.deleteRange eb ~1 1))
      val () = check "deleteRange negative count raises Subscript" (subscript (fn () => Buffer.deleteRange eb 1 ~1))
      val () = check "deleteRange overrun raises Subscript" (subscript (fn () => Buffer.deleteRange eb 2 3))
      val () = check "deleteRange start past length raises Subscript" (subscript (fn () => Buffer.deleteRange eb 5 0))
      val () = check "deleteRange maxInt count raises Subscript" (subscript (fn () => Buffer.deleteRange eb 1 maxInt))
      val () = check "deleteRange maxInt start raises Subscript" (subscript (fn () => Buffer.deleteRange eb maxInt 1))
      val () = check "replaceRange overrun raises Subscript" (subscript (fn () => Buffer.replaceRange eb 4 1 "x"))
      val () = check "replaceRange negative start raises Subscript" (subscript (fn () => Buffer.replaceRange eb ~1 0 "x"))
      val () = check "replaceRange negative count raises Subscript" (subscript (fn () => Buffer.replaceRange eb 0 ~1 "x"))
      val () = check "replaceRange maxInt count raises Subscript" (subscript (fn () => Buffer.replaceRange eb 0 maxInt "x"))
      val () = checkString "a refused edit changes nothing" ("abcd", Buffer.contents eb)
      val () = checkString "deleteRange of nothing at the end is allowed" ("abcd",
                 (Buffer.deleteRange eb 4 0; Buffer.contents eb))
      val () = check "edits cannot reach truncated bytes"
                 (let val b = holding "abcdefgh"
                  in Buffer.truncate b 4;
                     subscript (fn () => Buffer.insert b 5 "x")
                     andalso subscript (fn () => Buffer.deleteRange b 3 2)
                  end)

      val () = section "Buffer reverse / mapInPlace / shrinkToFit"

      val () = check "reverse agrees with List.rev at lengths 0 to 40"
                 (List.all (fn n =>
                    let val b = holding (pattern n)
                    in Buffer.reverse b;
                       Buffer.contents b = String.implode (List.rev (String.explode (pattern n)))
                    end) (upto 40))
      val () = checkString "reverse" ("dcba",
                 let val b = holding "abcd" in Buffer.reverse b; Buffer.contents b end)
      val () = checkString "reverse odd length" ("cba",
                 let val b = holding "abc" in Buffer.reverse b; Buffer.contents b end)
      val () = checkString "reverse touches only the live bytes" ("cbaZ",
                 let val b = holding "abcdef"
                 in Buffer.truncate b 3; Buffer.reverse b; Buffer.addChar b #"Z"; Buffer.contents b end)
      val () = checkString "reverse twice is the identity" (pattern 33,
                 let val b = holding (pattern 33) in Buffer.reverse b; Buffer.reverse b; Buffer.contents b end)
      val () = checkString "mapInPlace" ("HELLO, 42",
                 let val b = holding "Hello, 42" in Buffer.mapInPlace Char.toUpper b; Buffer.contents b end)
      val () = check "mapInPlace agrees with String.map"
                 (let val b = holding (pattern 70)
                      fun f c = Char.chr ((Char.ord c * 7 + 3) mod 256)
                  in Buffer.mapInPlace f b; Buffer.contents b = String.map f (pattern 70) end)
      val () = checkInt "mapInPlace on empty calls nothing" (0,
                 let val calls = ref 0
                 in Buffer.mapInPlace (fn c => (calls := !calls + 1; c)) (Buffer.empty ()); !calls end)
      val mp = holding "abcd"
      val visits = ref 0
      val () = Buffer.mapInPlace (fn c => (guarded visits; Buffer.addChar mp c; Char.toUpper c)) mp
               handle Runaway => ()
      val () = checkInt "mapInPlace does not visit appended bytes" (4, !visits)
      val () = checkString "mapInPlace callback may append" ("ABCDabcd", Buffer.contents mp)
      val mt = holding "abcd"
      val visits = ref 0
      val () = Buffer.mapInPlace (fn c => (guarded visits; Buffer.truncate mt 2; Char.toUpper c)) mt
      val () = checkInt "mapInPlace stops when the buffer is shortened" (2, !visits)
      val () = checkString "mapInPlace after shortening" ("AB", Buffer.contents mt)

      val sh = Buffer.empty ()
      val () = Buffer.reserve sh 1000
      val () = Buffer.addString sh "hello"
      val () = Buffer.shrinkToFit sh
      val () = checkInt "shrinkToFit stops at the minimum capacity" (16, Buffer.capacity sh)
      val () = checkString "shrinkToFit keeps the contents" ("hello", Buffer.contents sh)
      val () = Buffer.addString sh (pattern 30)
      val () = checkString "a shrunk buffer grows again" ("hello" ^ pattern 30, Buffer.contents sh)
      val sh2 = holding (pattern 100)
      val () = checkBool "growth leaves slack" (true, Buffer.capacity sh2 > 100)
      val () = Buffer.shrinkToFit sh2
      val () = checkInt "shrinkToFit to the exact length" (100, Buffer.capacity sh2)
      val () = checkString "shrinkToFit keeps long contents" (pattern 100, Buffer.contents sh2)
      val () = Buffer.shrinkToFit sh2
      val () = checkInt "shrinkToFit twice changes nothing" (100, Buffer.capacity sh2)
      val () = Buffer.addChar sh2 #"!"
      val () = checkString "append to an exactly full buffer" (pattern 100 ^ "!", Buffer.contents sh2)
      val sh3 = holding (pattern 100)
      val () = Buffer.clear sh3
      val () = Buffer.shrinkToFit sh3
      val () = checkInt "shrinkToFit after clear" (16, Buffer.capacity sh3)
      val () = checkInt "shrinkToFit after clear keeps length 0" (0, Buffer.length sh3)
      val () = checkInt "shrinkToFit on a fresh buffer" (16,
                 let val b = Buffer.empty () in Buffer.shrinkToFit b; Buffer.capacity b end)

      (* ================= search ================= *)

      val () = section "Buffer search"

      (* Reference search on a string. *)
      fun sIndexOf (hay, from, needle) =
        let
          val stop = String.size hay - String.size needle
          fun loop i =
            if i > stop then NONE
            else if String.isPrefix needle (String.extract (hay, i, NONE)) then SOME i
            else loop (i + 1)
        in loop from end
      val hay = "abracadabra, aaab"
      val hb = holding hay
      val hayLen = String.size hay
      val () = check "indexOfChar agrees with the string model from every position"
                 (List.all (fn c => List.all (fn from =>
                    Buffer.indexOfChar hb from c = sIndexOf (hay, from, String.str c))
                    (upto hayLen)) [#"a", #"b", #"r", #",", #"z", #" "])
      val needles = ["", "a", "abra", "bra", "aab", "aaab", "abracadabra, aaab", hay ^ "x", "zz", ", "]
      val () = check "indexOfString agrees with the string model from every position"
                 (List.all (fn s => List.all (fn from =>
                    Buffer.indexOfString hb from s = sIndexOf (hay, from, s))
                    (upto hayLen)) needles)
      val () = checkBool "indexOfChar first" (true, Buffer.indexOfChar hb 0 #"b" = SOME 1)
      val () = checkBool "indexOfChar from a later position" (true, Buffer.indexOfChar hb 2 #"b" = SOME 8)
      val () = checkBool "indexOfChar absent" (true, Buffer.indexOfChar hb 0 #"z" = NONE)
      val () = checkBool "indexOfChar from length finds nothing" (true, Buffer.indexOfChar hb hayLen #"a" = NONE)
      val () = checkBool "indexOfString first" (true, Buffer.indexOfString hb 0 "abra" = SOME 0)
      val () = checkBool "indexOfString next" (true, Buffer.indexOfString hb 1 "abra" = SOME 7)
      val () = checkBool "indexOfString with a repeated prefix" (true, Buffer.indexOfString hb 0 "aab" = SOME 14)
      val () = checkBool "indexOfString empty needle is found at from" (true, Buffer.indexOfString hb 5 "" = SOME 5)
      val () = checkBool "indexOfString empty needle at length" (true, Buffer.indexOfString hb hayLen "" = SOME hayLen)
      val () = checkBool "indexOfString needle longer than the buffer" (true, Buffer.indexOfString hb 0 (hay ^ hay) = NONE)
      val () = checkBool "indexOfString in an empty buffer" (true, Buffer.indexOfString (Buffer.empty ()) 0 "a" = NONE)
      val () = checkBool "indexOfString empty in empty" (true, Buffer.indexOfString (Buffer.empty ()) 0 "" = SOME 0)
      val () = check "indexOfChar negative raises Subscript" (subscript (fn () => Buffer.indexOfChar hb ~1 #"a"))
      val () = check "indexOfChar past length raises Subscript" (subscript (fn () => Buffer.indexOfChar hb (hayLen + 1) #"a"))
      val () = check "indexOfString negative raises Subscript" (subscript (fn () => Buffer.indexOfString hb ~1 "a"))
      val () = check "indexOfString past length raises Subscript" (subscript (fn () => Buffer.indexOfString hb (hayLen + 1) ""))
      val () = check "indexOfString maxInt raises Subscript" (subscript (fn () => Buffer.indexOfString hb maxInt "a"))
      val () = checkBool "lastIndexOfChar" (true, Buffer.lastIndexOfChar hb #"r" = SOME 9)
      val () = checkBool "lastIndexOfChar final byte" (true, Buffer.lastIndexOfChar hb #"b" = SOME (hayLen - 1))
      val () = checkBool "lastIndexOfChar absent" (true, Buffer.lastIndexOfChar hb #"z" = NONE)
      val () = checkBool "lastIndexOfChar on empty" (true, Buffer.lastIndexOfChar (Buffer.empty ()) #"a" = NONE)
      val stale = holding "abcXYZ"
      val () = Buffer.truncate stale 3
      val () = check "search ignores truncated bytes"
                 (Buffer.indexOfChar stale 0 #"X" = NONE
                  andalso Buffer.lastIndexOfChar stale #"Z" = NONE
                  andalso Buffer.indexOfString stale 0 "cX" = NONE
                  andalso not (Buffer.endsWith stale "XYZ")
                  andalso Buffer.endsWith stale "bc")
      val affixes = ["", "a", "ab", "abracadabra", hay, hay ^ "!", "b", "aab", "aaab", ", aaab", "bra"]
      val () = check "startsWith agrees with String.isPrefix"
                 (List.all (fn s => Buffer.startsWith hb s = String.isPrefix s hay) affixes)
      val () = check "endsWith agrees with String.isSuffix"
                 (List.all (fn s => Buffer.endsWith hb s = String.isSuffix s hay) affixes)
      val () = checkBool "startsWith" (true, Buffer.startsWith hb "abra")
      val () = checkBool "startsWith mismatch" (false, Buffer.startsWith hb "bra")
      val () = checkBool "endsWith" (true, Buffer.endsWith hb "aaab")
      val () = checkBool "endsWith mismatch" (false, Buffer.endsWith hb "aaa")
      val () = checkBool "empty buffer starts with empty" (true, Buffer.startsWith (Buffer.empty ()) "")
      val () = checkBool "empty buffer ends with empty" (true, Buffer.endsWith (Buffer.empty ()) "")
      val () = checkBool "empty buffer does not start with a" (false, Buffer.startsWith (Buffer.empty ()) "a")
      val () = checkBool "empty buffer does not end with a" (false, Buffer.endsWith (Buffer.empty ()) "a")

      val () = section "Buffer appi / foldi"

      val ib = holding "abc"
      val pairs = ref []
      val () = Buffer.appi (fn p => pairs := p :: !pairs) ib
      val () = check "appi visits (index, char) in order"
                 (List.rev (!pairs) = [(0, #"a"), (1, #"b"), (2, #"c")])
      val () = check "foldi passes the index"
                 (Buffer.foldi (fn (i, c, a) => (i, c) :: a) [] ib = [(2, #"c"), (1, #"b"), (0, #"a")])
      val () = checkInt "foldi sums indices" (4950,
                 Buffer.foldi (fn (i, _, a) => a + i) 0 (holding (pattern 100)))
      val () = checkInt "foldi on empty" (7, Buffer.foldi (fn (_, _, a) => a + 1) 7 (Buffer.empty ()))
      val () = checkInt "appi on empty calls nothing" (0,
                 let val calls = ref 0
                 in Buffer.appi (fn _ => calls := !calls + 1) (Buffer.empty ()); !calls end)
      val () = check "foldi agrees with foldChars"
                 (let val b = holding (pattern 60)
                  in Buffer.foldi (fn (_, c, a) => c :: a) [] b = Buffer.foldChars (op ::) [] b end)
      val ia = holding "ab"
      val visits = ref 0
      val () = Buffer.appi (fn (_, c) => (guarded visits; Buffer.addChar ia c)) ia
               handle Runaway => ()
      val () = checkInt "appi does not visit appended bytes" (2, !visits)
      val () = checkString "appi callback may append" ("abab", Buffer.contents ia)
      val ifb = holding "abc"
      val visits = ref 0
      val n3 = Buffer.foldi (fn (_, _, a) => (guarded visits; Buffer.clear ifb; a + 1)) 0 ifb
      val () = checkInt "foldi stops when the buffer is cleared" (1, n3)

      (* ================= model test ================= *)

      val () = section "Buffer against a string model"

      (* Replay 500 operations chosen by a fixed-seed LCG on a buffer and on a
         plain string, comparing after every step. *)
      val seed = ref (0w12345 : Word32.word)
      fun next bound =
        (seed := !seed * 0w1103515245 + 0w12345;
         Word32.toInt (Word32.mod (Word32.>> (!seed, 0w8), Word32.fromInt bound)))
      fun randString () =
        CharVector.tabulate (next 24, fn _ => Char.chr (65 + next 26))
      val model = ref ""
      val mbuf = Buffer.empty ()
      val other = holding "other-buffer"
      val opsRun = ref 0
      val maxLen = ref 0
      fun step () =
        let
          val m = !model
          val l = String.size m
          val () =
            case next 17 of
                0 => let val c = Char.chr (97 + next 26)
                     in Buffer.addChar mbuf c; model := m ^ String.str c end
              | 1 => let val s = randString ()
                     in Buffer.addString mbuf s; model := m ^ s end
              | 2 => let val s = randString ()
                         val a = next (String.size s + 1)
                         val n = next (String.size s - a + 1)
                     in Buffer.addSubstring mbuf (Substring.substring (s, a, n));
                        model := m ^ String.substring (s, a, n)
                     end
              | 3 => let val n = next 20 - 3
                     in Buffer.addChars mbuf #"." n;
                        model := m ^ cat (Int.max (n, 0), ".")
                     end
              | 4 => (Buffer.addBuffer mbuf other; model := m ^ "other-buffer")
              | 5 => if l > 200 then (Buffer.addBuffer mbuf other; model := m ^ "other-buffer")
                     else (Buffer.addBuffer mbuf mbuf; model := m ^ m)
              | 6 => let val n = next (l + 5) - 2
                     in Buffer.truncate mbuf n;
                        model := (if n < 0 then "" else if n < l then String.substring (m, 0, n) else m)
                     end
              | 7 => if next 8 = 0 then (Buffer.clear mbuf; model := "")
                     else let val i = next 2000 - 1000
                          in Buffer.addInt mbuf i; model := m ^ Int.toString i end
              | 8 => if l = 0 then ()
                     else let val i = next l
                          in Buffer.update mbuf i #"#";
                             model := sReplace (m, i, 1, "#")
                          end
              | 9 => let val pos = next (l + 1)
                         val s = randString ()
                     in Buffer.insert mbuf pos s; model := sReplace (m, pos, 0, s) end
              | 10 => let val start = next (l + 1)
                          val count = next (l - start + 1)
                      in Buffer.deleteRange mbuf start count;
                         model := sReplace (m, start, count, "")
                      end
              | 11 => let val start = next (l + 1)
                          val count = next (Int.min (l - start, 30) + 1)
                          val s = randString ()
                      in Buffer.replaceRange mbuf start count s;
                         model := sReplace (m, start, count, s)
                      end
              | 12 => (Buffer.reverse mbuf; model := revString m)
              | 13 => (Buffer.mapInPlace Char.toLower mbuf; model := String.map Char.toLower m)
              | 14 => (Buffer.shrinkToFit mbuf)
              | 15 => (Buffer.reserve mbuf (next 400))
              | _ => (Buffer.addLine mbuf "ln"; model := m ^ "ln\n")
        in
          opsRun := !opsRun + 1;
          maxLen := Int.max (!maxLen, Buffer.length mbuf);
          Buffer.contents mbuf = !model
          andalso Buffer.length mbuf = String.size (!model)
          andalso Buffer.capacity mbuf >= Buffer.length mbuf
          andalso Buffer.equal (mbuf, Buffer.fromString (!model))
        end
      fun replay 0 = true
        | replay k = step () andalso replay (k - 1)
      val agreed = replay 500
      val () = checkBool "500 random operations agree with the model after every step" (true, agreed)
      val () = checkInt "all 500 operations ran" (500, !opsRun)
      val () = checkBool "the replay grew the buffer past several doublings" (true, !maxLen > 128)
    in
      ()
    end
end
