(* demo.sml - build up a small message in a mutable Buffer, inspect it with
   sub/last/contentsSlice, shrink it with truncate/clear, then show the
   build/concat/concatWith helpers. Deterministic: no wall-clock, no
   unseeded randomness, identical output on every run and both compilers. *)

val () = print "sml-buffer demo\n\n"

val b = Buffer.new 16
val () = Buffer.addString b "Hello, "
val () = Buffer.addString b "world"
val () = Buffer.addChar b #"!"
val () = Buffer.addChar b #" "
val () = Buffer.addInt b 42
val () = print ("after initial appends -> " ^ Buffer.contents b ^ "\n")
val () = print ("length   = " ^ Int.toString (Buffer.length b) ^ "\n")
val () = print ("capacity = " ^ Int.toString (Buffer.capacity b) ^ "\n")

val () = print ("\nsub b 0           = " ^ String.str (Buffer.sub b 0) ^ "\n")
val () = print ("last b            = " ^ String.str (valOf (Buffer.last b)) ^ "\n")
val () = print ("contentsSlice 7 5 = " ^ Buffer.contentsSlice b 7 5 ^ "\n")

val () = Buffer.addLine b ""
val () = Buffer.addLine b "line one"
val () = Buffer.addLine b "line two"
val () = print ("\nafter addLine calls ->\n" ^ Buffer.contents b)

val beforeLen = Buffer.length b
val () = Buffer.truncate b 16
val () = print ("\ntruncate 16: length " ^ Int.toString beforeLen ^ " -> "
                ^ Int.toString (Buffer.length b) ^ ", contents = \""
                ^ Buffer.contents b ^ "\"\n")

val () = Buffer.clear b
val () = print ("\nclear: isEmpty = " ^ Bool.toString (Buffer.isEmpty b) ^ "\n")

val built = Buffer.build (fn nb =>
  (Buffer.addString nb "built[";
   Buffer.addChars nb #"*" 3;
   Buffer.addString nb "]=";
   Buffer.addInt nb (1 + 2 + 3)))
val () = print ("\nbuild result = " ^ built ^ "\n")

val () = print ("concat         = " ^ Buffer.concat ["a", "b", "c"] ^ "\n")
val () = print ("concatWith \",\" = " ^ Buffer.concatWith "," ["x", "y", "z"] ^ "\n")

(* A length-prefixed binary frame: reserve the prefix, write the payload,
   then back-fill the payload length. *)
val frame = Buffer.empty ()
val () = Buffer.addWord32BE frame 0w0
val () = Buffer.addWord8 frame 0wx01
val () = Buffer.addWord16LE frame 0wxBEEF
val () = Buffer.addUtf8 frame 0wx20AC
val () = Buffer.patchWord32BE frame 0 (Word32.fromInt (Buffer.length frame - 4))
val hex = Buffer.build (fn hb =>
  Buffer.addSeparated hb " " (Buffer.addHexByte hb)
    (Word8Vector.foldr (op ::) [] (Buffer.toBytes frame)))
val () = print ("\nframe bytes    = " ^ hex ^ "\n")

(* Text appends that write `-` rather than SML's `~`. *)
val json = Buffer.build (fn jb =>
  (Buffer.addString jb "{\"delta\": ";
   Buffer.addIntDec jb ~12;
   Buffer.addString jb ", \"ratio\": ";
   Buffer.addRealFixed jb 2 ~0.5;
   Buffer.addString jb ", \"id\": \"";
   Buffer.addIntPadded jb { width = 6, pad = #"0" } 42;
   Buffer.addString jb "\", \"ok\": ";
   Buffer.addBool jb true;
   Buffer.addString jb ", \"note\": \"";
   Buffer.addTranslated jb (fn #"\"" => "\\\"" | c => String.str c) "say \"hi\"";
   Buffer.addString jb "\"}"))
val () = print ("json           = " ^ json ^ "\n")

(* Editing and search in place. *)
val e = Buffer.fromString "Hello, world!"
val () = Buffer.replaceRange e 7 5 "buffer"
val () = Buffer.insert e 0 ">> "
val () = print ("\nafter edits    = " ^ Buffer.contents e ^ "\n")
val () = print ("indexOfString  = "
                ^ Int.toString (valOf (Buffer.indexOfString e 0 "buffer")) ^ "\n")
val () = print ("endsWith \"!\"   = " ^ Bool.toString (Buffer.endsWith e "!") ^ "\n")
val () = Buffer.deleteRange e 0 3
val () = Buffer.mapInPlace Char.toUpper e
val () = Buffer.reverse e
val () = print ("upper+reversed = " ^ Buffer.contents e ^ "\n")
