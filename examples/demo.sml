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
