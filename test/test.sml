(* Test suite for sml-json, standardized on the shared sml-test Harness. *)

structure Tests =
struct
  open Harness

  infix 1 >>= >>
  infix 1 <*
  infix 4 <*> <$>
  infixr 1 <|>
  infix 0 <?>

  open CharParsec
  open Json

(* json has no derived equality (it contains real), so tests use this:
 * JInt exact, JReal within a small tolerance, JObj compared as ordered
 * key/value lists (duplicate keys preserved, order significant). *)
fun jsonEq (a, b) =
    case (a, b) of
        (JNull, JNull) => true
      | (JBool x, JBool y) => x = y
      | (JInt x, JInt y) => x = y
      | (JReal x, JReal y) => Real.abs (x - y) < 1E~9
      | (JStr x, JStr y) => x = y
      | (JArr xs, JArr ys) => listEq (xs, ys)
      | (JObj xs, JObj ys) => memEq (xs, ys)
      | _ => false
and listEq (xs, ys) =
    length xs = length ys andalso
    ListPair.all jsonEq (xs, ys)
and memEq (xs, ys) =
    length xs = length ys andalso
    ListPair.all (fn ((k1, v1), (k2, v2)) => k1 = k2 andalso jsonEq (v1, v2))
                 (xs, ys)

fun okJson (r, expected) =
    case r of Ok v => jsonEq (v, expected) | Err _ => false

fun isErr r = case r of Err _ => true | Ok _ => false

fun errOff r = case r of Err e => SOME (#off (#pos e)) | Ok _ => NONE

(* ---- literals ---- *)
fun runLiteralTests () =
  let
    val () = check "null parses to JNull"
                   (okJson (parseJson "null", JNull))
    val () = check "true parses to JBool true"
                   (okJson (parseJson "true", JBool true))
    val () = check "false parses to JBool false"
                   (okJson (parseJson "false", JBool false))
    val () = check "leading/trailing whitespace around literal"
                   (okJson (parseJson "  null  ", JNull))
    val () = check "bare garbage literal fails"
                   (isErr (parseJson "nul"))
  in () end

(* ---- numbers ---- *)
fun runNumberTests () =
  let
    val () = check "0 -> JInt 0"        (okJson (parseJson "0", JInt 0))
    val () = check "-3 -> JInt ~3"      (okJson (parseJson "-3", JInt ~3))
    val () = check "42 -> JInt 42"      (okJson (parseJson "42", JInt 42))
    val () = check "3.14 -> JReal"      (okJson (parseJson "3.14", JReal 3.14))
    val () = check "1e10 -> JReal"      (okJson (parseJson "1e10", JReal 1E10))
    val () = check "-2.5E-3 -> JReal"   (okJson (parseJson "-2.5E-3", JReal (~2.5E~3)))
    val () = check "0.5 -> JReal"       (okJson (parseJson "0.5", JReal 0.5))
    val () = check "whitespace around number"
                   (okJson (parseJson "  -3  ", JInt ~3))
    (* rejects *)
    val () = check "reject leading-zero 01" (isErr (parseJson "01"))
    val () = check "reject +1"              (isErr (parseJson "+1"))
    val () = check "reject .5"              (isErr (parseJson ".5"))
    val () = check "reject 1."              (isErr (parseJson "1."))

    (* --- large integers: arbitrary precision, lossless, cross-compiler
       deterministic. A naive `int` parse overflowed under MLton (fixed-width,
       ~2^31) on ordinary values like a millisecond epoch timestamp, while
       succeeding under Poly/ML. `JInt` is now `IntInf.int`, so these parse
       losslessly to the same value on both compilers. *)
    fun inf s = valOf (IntInf.fromString s)
    val ms   = "1700000000000"                    (* ~1.7e12 ms timestamp, > 2^31 *)
    val big  = "9223372036854775808"              (* 2^63 *)
    val huge = "123456789012345678901234567890"   (* 30 digits *)
    val () = check "ms-timestamp parses losslessly"
                   (okJson (parseJson ms, JInt (inf ms)))
    val () = check "2^63 parses losslessly"
                   (okJson (parseJson big, JInt (inf big)))
    val () = check "30-digit integer parses losslessly"
                   (okJson (parseJson huge, JInt (inf huge)))
    val () = check "negative large integer"
                   (okJson (parseJson ("-" ^ big), JInt (inf ("~" ^ big))))
    (* parseJson must always return a result, never raise, on large input. *)
    val () = check "large input never raises"
                   ((case parseJson huge of Ok _ => true | Err _ => true)
                      handle _ => false)
    (* round-trip: a huge integer serializes back to its exact digits. *)
    val () = check "large integer round-trips through toString"
                   (case parseJson huge of
                        Ok v => JsonPretty.toString v = huge
                      | Err _ => false)
    (* asInt narrows in-range integers and rejects non-integers (both are
       compiler-independent; out-of-range narrowing is not, so is untested). *)
    val () = check "asInt narrows in-range" (asInt (JInt 42) = SOME 42)
    val () = check "asInt rejects non-integer" (asInt (JReal 1.0) = NONE)
  in () end

(* ---- strings ----
 * Note on SML string literals below: a backslash in JSON must be written as a
 * doubled backslash in the SML source. So the JSON text  "a\nb"  is the SML
 * literal  "\"a\\nb\"". *)
fun runStringTests () =
  let
    val () = check "empty string"
                   (okJson (parseJson "\"\"", JStr ""))
    val () = check "simple string"
                   (okJson (parseJson "\"hello\"", JStr "hello"))
    val () = check "string with spaces"
                   (okJson (parseJson "\"hello world\"", JStr "hello world"))
    val () = check "escaped quote and backslash"
                   (okJson (parseJson "\"a\\\"b\\\\c\"", JStr "a\"b\\c"))
    val () = check "escaped solidus"
                   (okJson (parseJson "\"a\\/b\"", JStr "a/b"))
    val () = check "control escapes \\b\\f\\n\\r\\t"
                   (okJson (parseJson "\"\\b\\f\\n\\r\\t\"",
                            JStr (implode [#"\b", #"\f", #"\n", #"\r", #"\t"])))
    val () = check "unicode escape \\u0041 -> A"
                   (okJson (parseJson "\"\\u0041\"", JStr "A"))
    val () = check "unicode escape lowercase hex \\u006a -> j"
                   (okJson (parseJson "\"\\u006a\"", JStr "j"))
    val () = check "string trailing whitespace tolerated"
                   (okJson (parseJson "  \"hi\"  ", JStr "hi"))
    (* rejects *)
    val () = check "reject unterminated string"
                   (isErr (parseJson "\"abc"))
    val () = check "reject raw control char (literal newline)"
                   (isErr (parseJson "\"a\nb\""))
    val () = check "reject bad escape"
                   (isErr (parseJson "\"a\\xb\""))
  in () end

(* ---- arrays + objects ---- *)
fun runArrayObjectTests () =
  let
    val () = check "empty array"
                   (okJson (parseJson "[]", JArr []))
    val () = check "array of ints"
                   (okJson (parseJson "[1,2,3]", JArr [JInt 1, JInt 2, JInt 3]))
    val () = check "array with whitespace"
                   (okJson (parseJson "[ 1 , 2 , 3 ]", JArr [JInt 1, JInt 2, JInt 3]))
    val () = check "mixed array"
                   (okJson (parseJson "[null,true,\"x\",1.5]",
                            JArr [JNull, JBool true, JStr "x", JReal 1.5]))
    val () = check "nested array"
                   (okJson (parseJson "[[1],[2,[3]]]",
                            JArr [JArr [JInt 1], JArr [JInt 2, JArr [JInt 3]]]))
    val () = check "empty object"
                   (okJson (parseJson "{}", JObj []))
    val () = check "single-member object"
                   (okJson (parseJson "{\"a\":1}", JObj [("a", JInt 1)]))
    val () = check "multi-member object"
                   (okJson (parseJson "{\"a\":1,\"b\":2}",
                            JObj [("a", JInt 1), ("b", JInt 2)]))
    val () = check "object with whitespace"
                   (okJson (parseJson "{ \"a\" : 1 , \"b\" : 2 }",
                            JObj [("a", JInt 1), ("b", JInt 2)]))
    val () = check "nested object"
                   (okJson (parseJson "{\"a\":{\"b\":[1,2]}}",
                            JObj [("a", JObj [("b", JArr [JInt 1, JInt 2])])]))
    val () = check "duplicate keys preserved in order"
                   (okJson (parseJson "{\"a\":1,\"a\":2}",
                            JObj [("a", JInt 1), ("a", JInt 2)]))
    val () = check "deeply nested smoke"
                   (okJson (parseJson "[[[[[1]]]]]",
                            JArr [JArr [JArr [JArr [JArr [JInt 1]]]]]))
    (* rejects *)
    val () = check "reject trailing comma in array"
                   (isErr (parseJson "[1,2,]"))
    val () = check "reject unclosed array"
                   (isErr (parseJson "[1,2"))
    val () = check "reject object with non-string key"
                   (isErr (parseJson "{1:2}"))
    val () = check "reject missing colon"
                   (isErr (parseJson "{\"a\" 1}"))
  in () end

(* ---- RFC 8259 conformance ----
 * Expected strings are written as decimal byte escapes. *)
fun runConformanceTests () =
  let
    fun parsesTo name (src, expected) =
        check name (okJson (parseJson src, expected))
    fun failsWith name (src, msg) =
        check name (case parseJson src of
                        Err e => String.isSubstring msg (errorToString e)
                      | Ok _ => false)
    fun rejects name src = check name (isErr (parseJson src))
    (* Poly/ML 5.9.2 reads these decimals as half their value. *)
    fun isExactly (src, e) =
        check ("reads exactly: " ^ src)
          (case parseJson src of
               Ok (JReal r) => Real.== (r, Math.pow (2.0, e)) | _ => false)
    val () = List.app isExactly
               [ ("2.220446049250313e-16", ~52.0), ("4.440892098500626E-16", ~51.0)
               , ("9223372036854775808.0", 63.0), ("0.99999999999999999", 0.0)
               , ("1.0", 0.0), ("0.0009765625", ~10.0) ]
    val () = check "reads exactly: -2.220446049250313e-16"
               (case parseJson "-2.220446049250313e-16" of
                    Ok (JReal r) => Real.== (r, ~ (Math.pow (2.0, ~52.0))) | _ => false)
    val lone = "lone surrogate"

    (* \uXXXX decodes to UTF-8; cases sit on each encoded-length boundary *)
    val () = parsesTo "\\u0000 -> NUL"     ("\"\\u0000\"", JStr "\000")
    val () = parsesTo "\\u007f -> 1 byte"  ("\"\\u007f\"", JStr "\127")
    val () = parsesTo "\\u0080 -> 2 bytes" ("\"\\u0080\"", JStr "\194\128")
    val () = parsesTo "\\u00e9 -> 2 bytes" ("\"\\u00e9\"", JStr "\195\169")
    val () = parsesTo "\\u07ff -> 2 bytes" ("\"\\u07ff\"", JStr "\223\191")
    val () = parsesTo "\\u0800 -> 3 bytes" ("\"\\u0800\"", JStr "\224\160\128")
    val () = parsesTo "\\u20ac -> 3 bytes" ("\"\\u20AC\"", JStr "\226\130\172")
    val () = parsesTo "\\ud7ff -> 3 bytes" ("\"\\ud7ff\"", JStr "\237\159\191")
    val () = parsesTo "\\ue000 -> 3 bytes" ("\"\\ue000\"", JStr "\238\128\128")
    val () = parsesTo "\\uffff -> 3 bytes" ("\"\\uffff\"", JStr "\239\191\191")
    val () = parsesTo "lowest surrogate pair (U+10000)"
                      ("\"\\ud800\\udc00\"", JStr "\240\144\128\128")
    val () = parsesTo "surrogate pair U+1F600"
                      ("\"\\ud83d\\ude00\"", JStr "\240\159\152\128")
    val () = parsesTo "highest surrogate pair (U+10FFFF)"
                      ("\"\\udbff\\udfff\"", JStr "\244\143\191\191")
    val () = parsesTo "text around a surrogate pair"
                      ("\"a\\ud83d\\ude00b\"", JStr "a\240\159\152\128b")
    val () = parsesTo "distinct escaped keys stay distinct"
                      ("{\"\\u0141\":1,\"A\":2}",
                       JObj [("\197\129", JInt 1), ("A", JInt 2)])
    val () = failsWith "lone high surrogate at end"    ("\"\\ud83d\"", lone)
    val () = failsWith "lone high surrogate then text" ("\"\\ud83dx\"", lone)
    val () = failsWith "lone high surrogate then \\n"  ("\"\\ud83d\\n\"", lone)
    val () = failsWith "high surrogate then non-low"   ("\"\\ud83d\\u0041\"", lone)
    val () = failsWith "two high surrogates"           ("\"\\ud83d\\ud83d\"", lone)
    val () = failsWith "lone low surrogate"            ("\"\\ude00\"", lone)
    val () = rejects "reject short \\u escape" "\"\\u12\""
    val () = rejects "reject non-hex \\u escape" "\"\\u12g4\""

    (* unescaped characters *)
    val () = parsesTo "raw DEL is allowed" ("\"\127\"", JStr "\127")
    val () = parsesTo "raw UTF-8 in a string"
                      ("\"\226\130\172\"", JStr "\226\130\172")
    val () = parsesTo "raw UTF-8 in a key"
                      ("{\"\195\169\":1}", JObj [("\195\169", JInt 1)])
    val () = check "every raw control character is rejected"
                   (List.all (fn i => isErr (parseJson ("\"" ^ str (chr i) ^ "\"")))
                             (List.tabulate (32, fn i => i)))
    val () = check "every single byte round-trips through toString"
                   (List.all (fn i =>
                      let val v = JStr (str (chr i))
                      in okJson (parseJson (JsonPretty.toString v), v) end)
                      (List.tabulate (256, fn i => i)))

    (* whitespace: space, tab, LF and CR only *)
    val () = parsesTo "all four whitespace characters, everywhere"
                      (" \t\r\n{ \"a\"\t:\n[\r1 ,\t2 ]\n}\r",
                       JObj [("a", JArr [JInt 1, JInt 2])])
    val () = List.app (fn (name, c) =>
                 (rejects ("reject " ^ name ^ " before value") (c ^ "1");
                  rejects ("reject " ^ name ^ " after value") ("1" ^ c);
                  rejects ("reject " ^ name ^ " in array") ("[" ^ c ^ "]");
                  rejects ("reject " ^ name ^ " after comma") ("[1," ^ c ^ "2]");
                  rejects ("reject " ^ name ^ " after colon") ("{\"a\":" ^ c ^ "1}")))
               [("form feed", "\f"), ("vertical tab", "\v")]

    (* reals outside the range of `real` *)
    val range = "number out of range"
    val () = failsWith "reject 1e999" ("1e999", range)
    val () = failsWith "reject -1e999" ("-1e999", range)
    val () = failsWith "reject 1e999 inside an array" ("[1e999]", range)
    val () = failsWith "reject a 20-digit exponent" ("1e99999999999999999999", range)
    val () = parsesTo "underflow reads as zero" ("1e-999", JReal 0.0)
    val () = parsesTo "a 20-digit negative exponent reads as zero"
                      ("1e-99999999999999999999", JReal 0.0)
    val () = parsesTo "zero with a 20-digit exponent is zero"
                      ("0e99999999999999999999", JReal 0.0)
    val () = parsesTo "leading zeros in an exponent are ignored"
                      ("25e-0000000000000000000001", JReal 2.5)
    val () = check "largest finite real round-trips"
                   (case parseJson "1.7976931348623157e308" of
                        Ok v => JsonPretty.toString v = "1.7976931348623157e308"
                      | Err _ => false)
    val () = check "caller-built infinity prints as null"
                   (JsonPretty.toString (JReal Real.posInf) = "null")

    val () = check "negative indent is treated as 0"
                   (JsonPretty.toStringIndent ~1 (JArr [JNull])
                    = JsonPretty.toStringIndent 0 (JArr [JNull]))
  in () end

(* ---- driver / errors ---- *)
fun errString r = case r of Err e => errorToString e | Ok _ => ""
fun errPos r = case r of Err e => SOME (#pos e) | Ok _ => NONE

fun runDriverTests () =
  let
    val () = check "reject trailing garbage after value"
                   (isErr (parseJson "true false"))
    val () = check "reject trailing garbage after array"
                   (isErr (parseJson "[1,2,3] x"))
    val () = check "empty input is an error"
                   (isErr (parseJson ""))
    val () = check "whitespace-only input is an error"
                   (isErr (parseJson "   "))
    (* errorToString is non-empty on failure *)
    val () = check "errorToString non-empty on failure"
                   (errString (parseJson "@") <> "")
    (* error reports position on the offending second line *)
    val () = check "error reports line/column"
                   (case errPos (parseJson "[1,\n2,\nx]") of
                        SOME p => #line p = 3 andalso #col p = 1
                      | NONE => false)
    (* deep nesting still parses (smoke) *)
    val () = check "deep nesting driver smoke"
                   (okJson (parseJson "[[[[[[[[1]]]]]]]]",
                            JArr [JArr [JArr [JArr [JArr [JArr [JArr [JArr [JInt 1]]]]]]]]))
  in () end

(* ---- serializer + round-trips ---- *)
fun runSerializerTests () =
  let
    open JsonPretty
    fun eqStr (a, b) = (a = b)
    (* minified output *)
    val () = check "toString null"   (eqStr (toString JNull, "null"))
    val () = check "toString true"   (eqStr (toString (JBool true), "true"))
    val () = check "toString JInt"   (eqStr (toString (JInt 42), "42"))
    val () = check "toString negative JInt uses -"
                   (eqStr (toString (JInt ~3), "-3"))
    val () = check "toString simple string"
                   (eqStr (toString (JStr "hi"), "\"hi\""))
    val () = check "toString re-escapes quote/backslash/newline"
                   (eqStr (toString (JStr "a\"b\\c\nd"), "\"a\\\"b\\\\c\\nd\""))
    val () = check "toString array"
                   (eqStr (toString (JArr [JInt 1, JInt 2]), "[1,2]"))
    val () = check "toString object"
                   (eqStr (toString (JObj [("a", JInt 1)]), "{\"a\":1}"))
    val () = check "toString empty array/object"
                   (eqStr (toString (JArr []) ^ toString (JObj []), "[]{}"))

    (* indented output: empty containers stay on one line *)
    val () = check "toStringIndent empty array one line"
                   (eqStr (toStringIndent 2 (JArr []), "[]"))
    val () = check "toStringIndent simple object"
                   (eqStr (toStringIndent 2 (JObj [("a", JInt 1)]),
                           "{\n  \"a\": 1\n}"))

    (* round-trips via jsonEq: parse o toString = identity *)
    val samples =
        [ JNull, JBool true, JBool false, JInt 0, JInt ~17, JInt 1000,
          JReal 3.14, JReal (~2.5E~3), JStr "", JStr "hello\nworld\t!",
          JStr "quote\"and\\slash/and\u0001ctrl",
          JArr [], JArr [JInt 1, JStr "x", JBool false, JNull],
          JObj [], JObj [("k", JArr [JInt 1, JInt 2]), ("nested", JObj [("z", JNull)])],
          JArr [JObj [("a", JInt 1)], JObj [("a", JInt 2)]] ]

    fun roundTripMin v =
        case parseJson (toString v) of
            Ok v' => jsonEq (v, v')
          | Err _ => false
    fun roundTripPretty v =
        case parseJson (toStringIndent 2 v) of
            Ok v' => jsonEq (v, v')
          | Err _ => false

    val () = check "round-trip (minified) all samples"
                   (List.all roundTripMin samples)
    val () = check "round-trip (indented) all samples"
                   (List.all roundTripPretty samples)
  in () end

(* ---- properties (sml-check) ----
 * A small hand-rolled recursive JSON generator, capped at depth 3 so
 * generation always terminates: at depth 0 only leaves (JNull/JBool/JInt/
 * JStr/JReal) are emitted, and at deeper levels JArr/JObj recurse into
 * strictly smaller-depth children. *)
fun runPropertyTests () =
  let
    val smallInt = Check.choose (~1000, 1000)
    val genKey = Check.stringOf (Check.charRange (#"a", #"z"))

    val genLeaf =
        Check.oneof
          [ Check.pure JNull
          , Check.map JBool Check.bool
          , Check.map (fn n => JInt (IntInf.fromInt n)) smallInt
          , Check.map JStr (Check.stringOf (Check.charRange (#"a", #"z")))
          , Check.map JReal Check.real
          ]

    fun genJson depth =
        if depth <= 0 then genLeaf
        else Check.oneof [ genLeaf, genLeaf, genArr depth, genObj depth ]
    and genArr depth =
        Check.bind (Check.choose (0, 3)) (fn n =>
          Check.map JArr (Check.listOfLen n (genJson (depth - 1))))
    and genObj depth =
        Check.bind (Check.choose (0, 3)) (fn n =>
          Check.map JObj
            (Check.listOfLen n (Check.tuple2 (genKey, genJson (depth - 1)))))

    val genValue = genJson 3

    (* parse (toString v) reproduces v exactly (up to jsonEq's real
       tolerance). *)
    val () =
      Harness.check "prop: parse (toString v) = SOME v (via jsonEq)"
        (case Check.quickCheck
                (Check.forAll genValue JsonPretty.toString
                   (fn v =>
                      case parseJson (JsonPretty.toString v) of
                          Ok v' => jsonEq (v, v')
                        | Err _ => false)) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* parse (toStringIndent 2 v) reproduces v exactly too: pretty-printing
       is purely cosmetic whitespace and must not change the parsed value. *)
    val () =
      Harness.check "prop: parse (toStringIndent 2 v) = SOME v (via jsonEq)"
        (case Check.quickCheck
                (Check.forAll genValue JsonPretty.toString
                   (fn v =>
                      case parseJson (JsonPretty.toStringIndent 2 v) of
                          Ok v' => jsonEq (v, v')
                        | Err _ => false)) of
             Check.Passed _ => true
           | Check.Failed _ => false)
  in () end

  fun run () =
    (runLiteralTests ();
     runNumberTests ();
     runStringTests ();
     runArrayObjectTests ();
     runConformanceTests ();
     runDriverTests ();
     runSerializerTests ();
     runPropertyTests ();
     Harness.run ())
end
