(* demo.sml - parse a small JSON document, inspect it, round-trip it through
   both serializers, and show a parse error; then the same with the
   sml-parsec-free entry point, the JsonUtil accessors and the serializer
   options. Deterministic: identical output on every run and under both
   compilers. *)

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

(* ---- the same without sml-parsec types ---- *)
structure U = JsonUtil

val () = print "\nJson.parseText with a duplicate-key policy and UTF-8 validation:\n"
val strict : J.parseOptions =
  { maxDepth = SOME 64, duplicateKeys = J.RejectDup
  , allowBom = true, validateUtf8 = true }
val () =
  List.app
    (fn src =>
        print ("  " ^ src ^ "  =>  "
               ^ (case J.parseTextWith strict src of
                      J.Parsed j => P.toString j
                    | J.ParseFailed e => J.parseErrorToString e)
               ^ "\n"))
    ["{\"a\":1,\"b\":[true,null]}", "{\"a\":1,\"a\":2}", "[1,x]"]

val () = print "\nJsonUtil accessors on the first document:\n"
val () =
  print ("  name  = " ^ getOpt (Option.mapPartial U.asString (U.get v "name"), "?") ^ "\n"
         ^ "  tags[1] = "
         ^ getOpt (Option.mapPartial U.asString
                     (Option.mapPartial (fn t => U.at t 1) (U.get v "tags")), "?") ^ "\n"
         ^ "  type of ratio = "
         ^ (case U.get v "ratio" of SOME j => U.typeName j | NONE => "?") ^ "\n"
         ^ "  keys  = " ^ String.concatWith "," (U.keys v) ^ "\n")

val () = print "\nJsonUtil.equal ignores member order and 1 vs 1.0:\n"
val () =
  case (J.parseText "{\"x\":1,\"y\":[2.0]}", J.parseText "{\"y\":[2],\"x\":1.0}") of
      (J.Parsed a, J.Parsed b) =>
        print ("  equal = " ^ Bool.toString (U.equal (a, b))
               ^ ", equalOrdered = " ^ Bool.toString (U.equalOrdered (a, b)) ^ "\n")
    | _ => print "  unexpectedly failed to parse\n"

val () = print "\nJsonPretty.toStringWith (sorted keys, short reals, ASCII only):\n"
val () =
  print (P.toStringWith
           { indent = SOME 2, sortKeys = true, asciiOnly = true
           , escapeSlash = false, nonFinite = P.AsNull, shortReals = true }
           (U.insert ("caf\195\169", J.JReal (1.0 / 10.0)) v)
         ^ "\n")
