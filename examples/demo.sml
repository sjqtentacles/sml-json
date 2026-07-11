(* demo.sml - parse a small JSON document, inspect it, round-trip it through
   both serializers, and show a parse error. Deterministic: identical output
   on every run and under both compilers. *)

structure J = Json
structure P = JsonPretty

val doc =
  "{\"name\":\"sml-json\",\"stable\":true,\"count\":42,\"ratio\":2.5,\"tags\":[\"json\",\"parser\"],\"meta\":null}"

val () = print "Input document:\n"
val () = print (doc ^ "\n\n")

val v = case J.parseJson doc of
            CharParsec.Ok v => v
          | CharParsec.Err e => raise Fail (CharParsec.errorToString e)

val () = print "Compact round-trip (JsonPretty.toString):\n"
val () = print (P.toString v ^ "\n\n")

val () = print "Indented round-trip (JsonPretty.toStringIndent 2):\n"
val () = print (P.toStringIndent 2 v ^ "\n\n")

val count =
  case v of
      J.JObj fields =>
        (case List.find (fn (k, _) => k = "count") fields of
             SOME (_, j) => J.asInt j
           | NONE => NONE)
    | _ => NONE

val () = print ("Json.asInt on the \"count\" field: "
               ^ (case count of SOME n => Int.toString n | NONE => "NONE")
               ^ "\n\n")

val () = print "Parsing invalid JSON (\"{\"):\n"
val () =
  case J.parseJson "{" of
      CharParsec.Ok _ => print "  unexpectedly parsed\n"
    | CharParsec.Err e => print ("  " ^ CharParsec.errorToString e ^ "\n")
