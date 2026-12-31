(* test/features.sml -- tests for the scanner-based parser and its options
 * (Json.parseText / parseTextWith), the member-list helpers, JsonUtil, and
 * the serializer options and shortest real printing in JsonPretty.
 *
 * Reals are built here by arithmetic whose result IEEE 754 fixes exactly
 * (a quotient such as 1.0 / 10.0 is the double nearest 0.1), never read
 * from decimal literals, so the expected values do not depend on how a
 * compiler converts source text. Nothing here calls Real.fromString, and
 * the library does not either, so no result depends on how well a
 * platform reads or rounds decimals. *)

structure Gen =
struct
  open Json

  fun halve (x : real, 0) = x
    | halve (x, k) = halve (x / 2.0, k - 1)
  fun double (x : real, 0) = x
    | double (x, k) = double (x * 2.0, k - 1)
  fun scale (x, e) = if e >= 0 then double (x, e) else halve (x, ~e)
  fun pow10 0 = 1.0
    | pow10 k = 10.0 * pow10 (k - 1)        (* exact up to 10^22 *)

  (* f * 2^e as a real, for 0 <= f < 2^53; exact whenever the product is
     representable. *)
  fun realOf (f : IntInf.int, e : int) : real =
      let val (hi, lo) = IntInf.quotRem (f, 67108864)
      in scale (Real.fromInt (IntInf.toInt hi) * Real.fromInt 67108864
                + Real.fromInt (IntInf.toInt lo), e)
      end

  val two52 : IntInf.int = IntInf.pow (2, 52)

  (* A 52-bit integer from two draws that fit MLton's 32-bit int. *)
  val bits52 : IntInf.int Check.gen =
      Check.map2 (fn hi => fn lo =>
                     IntInf.fromInt hi * 67108864 + IntInf.fromInt lo)
                 (Check.choose (0, 67108863)) (Check.choose (0, 67108863))

  (* A positive double as (f, e) with value f * 2^e: normal numbers over the
     whole exponent range, subnormals, and powers of two (where the gap to
     the next double below is half the gap above). *)
  val mantExp : (IntInf.int * int) Check.gen =
      Check.frequency
        [ (6, Check.map2 (fn m => fn e => (two52 + m, e))
                         bits52 (Check.choose (~1074, 971)))
        , (3, Check.map2 (fn m => fn e => (two52 + m, e))
                         bits52 (Check.choose (~80, 20)))
        , (2, Check.map (fn m => (m + 1, ~1074)) bits52)
        , (1, Check.map (fn e => (two52, e)) (Check.choose (~1074, 971))) ]

  val anyReal : real Check.gen =
      Check.map2 (fn (f, e) => fn neg => if neg then ~ (realOf (f, e)) else realOf (f, e))
                 mantExp Check.bool

  (* Integers small and large, past 2^31 and 2^63. *)
  val anyInt : IntInf.int Check.gen =
      Check.frequency
        [ (3, Check.map IntInf.fromInt (Check.choose (~1000, 1000)))
        , (1, Check.map2 (fn m => fn neg => if neg then ~m else m) bits52 Check.bool)
        , (1, Check.map2 (fn m => fn k => (m - IntInf.pow (2, 51)) * IntInf.pow (2, k))
                         bits52 (Check.choose (0, 80))) ]

  (* Strings over every kind of byte the escaping code treats differently. *)
  val textChar : char Check.gen =
      Check.frequency
        [ (8, Check.charRange (#"a", #"z"))
        , (2, Check.elements [#"\"", #"\\", #"/", #" ", #"\127"])
        , (2, Check.charRange (#"\000", #"\031"))
        , (2, Check.charRange (#"\128", #"\255")) ]
  val text : string Check.gen = Check.stringOf textChar

  (* Well-formed UTF-8 text: code points from each encoded length. *)
  fun utf8 cp =
      let fun cont n = Char.chr (0x80 + n mod 64)
      in if cp < 0x80 then String.str (Char.chr cp)
         else if cp < 0x800 then String.implode [Char.chr (0xC0 + cp div 64), cont cp]
         else if cp < 0x10000 then
           String.implode [Char.chr (0xE0 + cp div 4096), cont (cp div 64), cont cp]
         else String.implode [Char.chr (0xF0 + cp div 262144), cont (cp div 4096),
                              cont (cp div 64), cont cp]
      end
  val codePoint : int Check.gen =
      Check.frequency
        [ (4, Check.choose (0, 0x7F)), (2, Check.choose (0x80, 0x7FF))
        , (2, Check.choose (0x800, 0xD7FF)), (1, Check.choose (0xE000, 0xFFFF))
        , (2, Check.choose (0x10000, 0x10FFFF)) ]
  val utf8Text : string Check.gen =
      Check.map (String.concat o List.map utf8) (Check.listOf codePoint)

  (* Keys from a tiny alphabet, so objects often repeat one. *)
  val key : string Check.gen =
      Check.frequency
        [ (3, Check.elements ["a", "b", "c", "", "k\"1", "\195\169"])
        , (1, text) ]

  fun jsonWith (leafReal : real Check.gen) =
      let
        val leaf =
            Check.oneof
              [ Check.pure JNull
              , Check.map JBool Check.bool
              , Check.map JInt anyInt
              , Check.map JStr text
              , Check.map JReal leafReal ]
        fun value depth =
            if depth <= 0 then leaf
            else Check.oneof [leaf, leaf, arr depth, obj depth]
        and arr depth =
            Check.bind (Check.choose (0, 4)) (fn n =>
              Check.map JArr (Check.listOfLen n (value (depth - 1))))
        and obj depth =
            Check.bind (Check.choose (0, 4)) (fn n =>
              Check.map JObj (Check.listOfLen n (Check.tuple2 (key, value (depth - 1)))))
      in
        value 3
      end

  val json : json Check.gen = jsonWith anyReal

  fun holds numTests property =
      case Check.check {seed = Check.defaultSeed, numTests = numTests} property of
          Check.Passed _ => true
        | Check.Failed _ => false
end

structure Features =
struct
  open Harness
  open Json

  structure U = JsonUtil
  structure P = JsonPretty

  val lenient : parseOptions =
      {maxDepth = NONE, duplicateKeys = KeepAll, allowBom = false, validateUtf8 = false}
  fun withDepth d : parseOptions =
      {maxDepth = d, duplicateKeys = KeepAll, allowBom = false, validateUtf8 = false}
  fun withDups p : parseOptions =
      {maxDepth = NONE, duplicateKeys = p, allowBom = false, validateUtf8 = false}
  val bomOk : parseOptions =
      {maxDepth = NONE, duplicateKeys = KeepAll, allowBom = true, validateUtf8 = false}
  val strict : parseOptions =
      {maxDepth = NONE, duplicateKeys = KeepAll, allowBom = false, validateUtf8 = true}

  fun parsed opts src = case parseTextWith opts src of Parsed v => SOME v | ParseFailed _ => NONE
  fun viaParsec src = case parseJson src of CharParsec.Ok v => SOME v | CharParsec.Err _ => NONE

  fun same (SOME a, b) = U.equalOrdered (a, b)
    | same (NONE, _) = false

  (* the same value, the same sign of zero included *)
  fun sameReal (x : real, y : real) =
      Real.== (x, y) andalso Real.signBit x = Real.signBit y

  fun repeat (s, k) = String.concat (List.tabulate (k, fn _ => s))

  (* A running digest of strings, so a difference between the compilers in
     text that no fixed expectation pins shows up in the test output. *)
  fun digest (strings : string list) : string =
      let
        fun step (c, h : IntInf.int) = (h * 131 + IntInf.fromInt (Char.ord c)) mod 2147483629
        fun one (s, h) = CharVector.foldl step ((h * 131 + 1) mod 2147483629) s
      in
        IntInf.toString (List.foldl one 7 strings)
      end

  (* ---- Json.parseText / parseTextWith ---- *)
  fun runScannerTests () =
    let
      val () = check "parseText: scalars"
                 (same (parsed lenient "null", JNull)
                  andalso same (parsed lenient " true ", JBool true)
                  andalso same (parsed lenient "false", JBool false)
                  andalso same (parsed lenient "-12", JInt ~12)
                  andalso same (parsed lenient "\"a\\nb\"", JStr "a\nb"))
      val () = check "parseText: nested document"
                 (same (parsed lenient "{ \"a\" : [1, 2.5, {\"b\":null}], \"c\":\"\" }",
                        JObj [("a", JArr [JInt 1, JReal 2.5, JObj [("b", JNull)]]),
                              ("c", JStr "")]))
      val () = check "parseText is parseTextWith defaultParseOptions"
                 (case (parseText "[1,[2]]", parseTextWith defaultParseOptions "[1,[2]]") of
                      (Parsed a, Parsed b) => U.equalOrdered (a, b)
                    | _ => false)
      val () = check "defaultParseOptions"
                 (#maxDepth defaultParseOptions = SOME 512
                  andalso (case #duplicateKeys defaultParseOptions of KeepAll => true | _ => false)
                  andalso not (#allowBom defaultParseOptions)
                  andalso not (#validateUtf8 defaultParseOptions))
      val () = check "parseText: integer of any size"
                 (same (parsed lenient "-123456789012345678901234567890",
                        JInt (~ (valOf (IntInf.fromString "123456789012345678901234567890")))))
      val () = check "parseText: -0.0 keeps its sign, -0 is the integer 0"
                 (case (parsed lenient "-0.0", parsed lenient "-0") of
                      (SOME (JReal r), SOME (JInt 0)) => sameReal (r, ~0.0)
                    | _ => false)
      val () = check "parseText: escapes, surrogate pair, raw UTF-8"
                 (same (parsed lenient "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u00e9\\ud83d\\ude00\226\130\172\"",
                        JStr "\"\\/\b\f\n\r\t\195\169\240\159\152\128\226\130\172"))
      val () = check "parseText: a string with no escape is returned whole"
                 (same (parsed lenient "\"plain text\"", JStr "plain text"))

      (* errors: position and message *)
      fun fails name (src, line, col, offset, msg) =
          check ("parseText error: " ^ name)
                (case parseTextWith lenient src of
                     ParseFailed e =>
                       #line e = line andalso #col e = col andalso #offset e = offset
                       andalso #msg e = msg
                   | Parsed _ => false)
      val () = fails "empty input" ("", 1, 1, 0, "expected JSON value")
      val () = fails "whitespace only" (" \n ", 2, 2, 3, "expected JSON value")
      val () = fails "missing value" ("[1,x]", 1, 4, 3, "expected JSON value")
      val () = fails "on the third line" ("[1,\n2,\nx]", 3, 1, 7, "expected JSON value")
      val () = fails "column counts bytes" ("[\"\226\130\172\",x]", 1, 8, 7, "expected JSON value")
      val () = fails "missing colon" ("{\"a\" 1}", 1, 6, 5, "expected ':'")
      val () = fails "unclosed array" ("[1,2", 1, 5, 4, "expected ',' or ']'")
      val () = fails "unclosed object" ("{\"a\":1", 1, 7, 6, "expected ',' or '}'")
      val () = fails "trailing comma in object" ("{\"a\":1,}", 1, 8, 7, "expected a string key")
      val () = fails "non-string key" ("{1:2}", 1, 2, 1, "expected a string key")
      val () = fails "unterminated string" ("\"abc", 1, 5, 4, "unterminated string")
      val () = fails "raw newline in string" ("\"a\nb\"", 1, 3, 2,
                                               "unescaped control character in string")
      val () = fails "bad escape" ("\"a\\qb\"", 1, 3, 2, "invalid escape in string")
      val () = fails "short \\u escape" ("\"\\u12\"", 1, 4, 3,
                                          "expected four hex digits after \\u")
      val () = fails "lone high surrogate" ("\"\\ud83d\"", 1, 2, 1, "lone surrogate in \\u escape")
      val () = fails "lone low surrogate" ("\"x\\ude00\"", 1, 3, 2, "lone surrogate in \\u escape")
      val () = fails "high surrogate then non-low" ("\"\\ud83d\\u0041\"", 1, 2, 1,
                                                     "lone surrogate in \\u escape")
      val () = fails "truncated literal" ("tru", 1, 1, 0, "invalid literal (expected true)")
      val () = fails "wrong literal" ("[nul]", 1, 2, 1, "invalid literal (expected null)")
      val () = fails "leading zero" ("01", 1, 1, 0, "leading zero in number")
      val () = fails "lone minus" ("-", 1, 2, 1, "expected a digit")
      val () = fails "no digit after the point" ("1.", 1, 3, 2, "expected a digit after '.'")
      val () = fails "no digit in exponent" ("1e+", 1, 4, 3, "expected a digit in exponent")
      val () = fails "real out of range" ("[1e999]", 1, 2, 1, "number out of range")
      val () = fails "trailing text" ("true false", 1, 6, 5,
                                       "unexpected text after the JSON value")
      val () = fails "form feed is not whitespace" ("[\f]", 1, 2, 1, "expected JSON value")
      val () = checkString "parseErrorToString"
                 ("parse error at line 3, column 1: expected JSON value",
                  case parseText "[1,\n2,\nx]" of
                      ParseFailed e => parseErrorToString e
                    | Parsed _ => "")
      val () = checkString "parseErrorToString has CharParsec's shape"
                 (case parseJson "{\"a\" 1}" of
                      CharParsec.Err e => CharParsec.errorToString e
                    | CharParsec.Ok _ => "parsed",
                  case parseText "{\"a\" 1}" of
                      ParseFailed e => parseErrorToString e
                    | Parsed _ => "")

      (* maxDepth *)
      fun depthOk (d, src) = isSome (parsed (withDepth d) src)
      val () = check "maxDepth 0 admits scalars only"
                 (depthOk (SOME 0, "1") andalso depthOk (SOME 0, "\"s\"")
                  andalso not (depthOk (SOME 0, "[]")) andalso not (depthOk (SOME 0, "{}")))
      val () = check "maxDepth 1 admits one level"
                 (depthOk (SOME 1, "[1,2]") andalso depthOk (SOME 1, "{\"a\":1}")
                  andalso not (depthOk (SOME 1, "[[]]"))
                  andalso not (depthOk (SOME 1, "{\"a\":[]}")))
      val () = check "maxDepth counts nesting, not the number of containers"
                 (depthOk (SOME 2, "[[],[],{\"a\":1},[]]")
                  andalso not (depthOk (SOME 2, "[[],[[]]]")))
      val () = check "a negative maxDepth is treated as 0"
                 (depthOk (SOME ~5, "null") andalso not (depthOk (SOME ~5, "[]")))
      val () = check "maxDepth error names the limit and the bracket"
                 (case parseTextWith (withDepth (SOME 2)) "[1, [2, [3]]]" of
                      ParseFailed {offset, line, col, msg} =>
                        offset = 8 andalso line = 1 andalso col = 9
                        andalso msg = "nesting deeper than 2"
                    | Parsed _ => false)
      val deep512 = repeat ("[", 512) ^ repeat ("]", 512)
      val deep513 = "[" ^ deep512 ^ "]"
      val () = check "default limit: 512 levels parse, 513 do not"
                 (isSome (parsed defaultParseOptions deep512)
                  andalso not (isSome (parsed defaultParseOptions deep513))
                  andalso isSome (parsed lenient deep513))
      val () = check "maxDepth NONE: 100,000 levels parse"
                 (case parsed lenient (repeat ("[", 100000) ^ repeat ("]", 100000)) of
                      SOME v => U.fold (fn (_, n) => n + 1) 0 v = 100000
                    | NONE => false)

      (* duplicate keys *)
      val dupSrc = "{\"a\":1,\"b\":2,\"a\":3,\"c\":4,\"b\":5,\"a\":6}"
      val () = check "KeepAll keeps every member in order"
                 (same (parsed (withDups KeepAll) dupSrc,
                        JObj [("a", JInt 1), ("b", JInt 2), ("a", JInt 3),
                              ("c", JInt 4), ("b", JInt 5), ("a", JInt 6)]))
      val () = check "KeepFirst keeps the first of each key"
                 (same (parsed (withDups KeepFirst) dupSrc,
                        JObj [("a", JInt 1), ("b", JInt 2), ("c", JInt 4)]))
      val () = check "KeepLast keeps the last of each key"
                 (same (parsed (withDups KeepLast) dupSrc,
                        JObj [("c", JInt 4), ("b", JInt 5), ("a", JInt 6)]))
      val () = check "RejectDup fails at the repeated key"
                 (case parseTextWith (withDups RejectDup) dupSrc of
                      ParseFailed {offset, msg, ...} =>
                        offset = 13 andalso msg = "duplicate key \"a\""
                    | Parsed _ => false)
      val () = check "RejectDup accepts distinct keys"
                 (same (parsed (withDups RejectDup) "{\"a\":1,\"b\":{\"a\":2}}",
                        JObj [("a", JInt 1), ("b", JObj [("a", JInt 2)])]))
      val () = check "the policy reaches nested objects"
                 (same (parsed (withDups KeepLast) "[{\"x\":{\"k\":1,\"k\":2}}]",
                        JArr [JObj [("x", JObj [("k", JInt 2)])]])
                  andalso not (isSome (parsed (withDups RejectDup)
                                              "[{\"x\":{\"k\":1,\"k\":2}}]")))
      val () = check "keys that differ only by an escape are the same key"
                 (not (isSome (parsed (withDups RejectDup) "{\"a\":1,\"\\u0061\":2}")))

      (* byte-order mark *)
      val bom = "\239\187\191"
      val () = check "a BOM is rejected unless allowBom"
                 (not (isSome (parsed lenient (bom ^ "{}")))
                  andalso same (parsed bomOk (bom ^ "{}"), JObj []))
      val () = check "allowBom: input without a BOM still parses"
                 (same (parsed bomOk "[1]", JArr [JInt 1]))
      val () = check "allowBom skips one BOM only, and needs a value after it"
                 (not (isSome (parsed bomOk (bom ^ bom ^ "1")))
                  andalso not (isSome (parsed bomOk bom))
                  andalso not (isSome (parsed bomOk ("1" ^ bom))))
      val () = check "allowBom: error offsets count the BOM"
                 (case parseTextWith bomOk (bom ^ "x") of
                      ParseFailed {offset, col, ...} => offset = 3 andalso col = 4
                    | Parsed _ => false)

      (* UTF-8 validation *)
      fun q s = "\"" ^ s ^ "\""
      val wellFormed =
          [ "\194\128", "\223\191"                       (* U+0080, U+07FF *)
          , "\224\160\128", "\237\159\191"               (* U+0800, U+D7FF *)
          , "\238\128\128", "\239\191\191"               (* U+E000, U+FFFF *)
          , "\240\144\128\128", "\244\143\191\191"       (* U+10000, U+10FFFF *)
          , "a\195\169b\226\130\172c\240\159\152\128" ]
      val malformed =
          [ "\128", "\191"                               (* lone continuation *)
          , "\192\128", "\193\191"                       (* overlong, 2 bytes *)
          , "\224\128\128", "\224\159\191"               (* overlong, 3 bytes *)
          , "\240\128\128\128", "\240\143\191\191"       (* overlong, 4 bytes *)
          , "\237\160\128", "\237\191\191"               (* surrogates *)
          , "\244\144\128\128", "\245\128\128\128"       (* beyond U+10FFFF *)
          , "\248\136\128\128\128", "\254", "\255"       (* never valid *)
          , "\194", "\226\130", "\240\159\152"           (* cut short *)
          , "\194a", "\226\130a", "\226a\172"            (* continuation missing *)
          , "ok\195" ]
      val () = check "validateUtf8 accepts well-formed text at every length boundary"
                 (List.all (fn s => same (parsed strict (q s), JStr s)) wellFormed)
      val () = check "validateUtf8 rejects every malformed sequence"
                 (List.all (fn s => not (isSome (parsed strict (q s)))) malformed)
      val () = check "without validateUtf8 the same bytes pass through"
                 (List.all (fn s => same (parsed lenient (q s), JStr s)) malformed)
      val () = check "validateUtf8 covers object keys"
                 (not (isSome (parsed strict "{\"\255\":1}"))
                  andalso same (parsed strict "{\"\195\169\":1}", JObj [("\195\169", JInt 1)]))
      val () = check "validateUtf8 error points at the bad byte"
                 (case parseTextWith strict "[\"ab\237\160\128\"]" of
                      ParseFailed {offset, msg, ...} =>
                        offset = 4 andalso msg = "invalid UTF-8 in string"
                    | Parsed _ => false)
      val () = check "prop: validateUtf8 accepts generated UTF-8"
                 (Gen.holds 200
                    (Check.forAll Gen.utf8Text String.toString
                       (fn s => same (parsed strict (P.toString (JStr s)), JStr s))))

      (* the two parsers agree *)
      val () = check "prop: parseTextWith agrees with parseJson on printed values"
                 (Gen.holds 300
                    (Check.forAll Gen.json P.toString
                       (fn v =>
                          let val src = P.toStringIndent 1 v
                          in case (viaParsec src, parsed lenient src) of
                                 (SOME a, SOME b) =>
                                   U.equalOrdered (a, b) andalso U.equalOrdered (a, v)
                               | _ => false
                          end)))
      (* damage a document at one place: both parsers must still agree on
         whether it parses, and on the value when it does *)
      val edit =
          Check.tuple3 (Check.choose (0, 2), Check.choose (0, 100000),
                        Check.elements (String.explode "[]{},:\"\\ \n019eE.+-tfnu/\000\012\255"))
      fun damage (src, (kind, at, c)) =
          let
            val n = String.size src
            val i = if n = 0 then 0 else at mod n
            val head = String.substring (src, 0, i)
          in
            case kind of
                0 => head ^ String.extract (src, Int.min (n, i + 1), NONE)
              | 1 => head ^ String.str c ^ String.extract (src, i, NONE)
              | _ => head ^ String.str c ^ String.extract (src, Int.min (n, i + 1), NONE)
          end
      val () = check "prop: parseTextWith agrees with parseJson on damaged documents"
                 (Gen.holds 1500
                    (Check.forAll (Check.tuple2 (Gen.json, edit))
                       (fn (v, _) => P.toString v)
                       (fn (v, e) =>
                          let val src = damage (P.toString v, e)
                          in case (viaParsec src, parsed lenient src) of
                                 (SOME a, SOME b) => U.equalOrdered (a, b)
                               | (NONE, NONE) => true
                               | _ => false
                          end)))
    in () end

  (* ---- Json.dedupMembers / sortMembers ---- *)
  fun runMemberTests () =
    let
      val ms = [("b", 1), ("a", 2), ("b", 3), ("c", 4), ("a", 5), ("b", 6)]
      fun show kvs = String.concatWith "," (List.map (fn (k, v) => k ^ Int.toString v) kvs)
      val () = checkString "dedupMembers KeepAll" ("b1,a2,b3,c4,a5,b6", show (dedupMembers KeepAll ms))
      val () = checkString "dedupMembers KeepFirst" ("b1,a2,c4", show (dedupMembers KeepFirst ms))
      val () = checkString "dedupMembers KeepLast" ("c4,a5,b6", show (dedupMembers KeepLast ms))
      val () = check "dedupMembers RejectDup raises with the first repeated key"
                 ((ignore (dedupMembers RejectDup ms); false)
                  handle DuplicateKey k => k = "b")
      val () = checkString "dedupMembers RejectDup returns distinct members unchanged"
                 ("b1,a2,c3", show (dedupMembers RejectDup [("b", 1), ("a", 2), ("c", 3)]))
      val () = check "dedupMembers on empty and single lists"
                 (List.all (fn p => null (dedupMembers p ([] : (string * int) list))
                                    andalso dedupMembers p [("k", 1)] = [("k", 1)])
                           [KeepAll, KeepFirst, KeepLast, RejectDup])
      val () = checkString "dedupMembers: the empty key is a key like any other"
                 ("2", show (dedupMembers KeepLast [("", 1), ("", 2)]))
      val () = checkString "sortMembers sorts by key and keeps repeats in order"
                 ("a2,a5,b1,b3,b6,c4", show (sortMembers ms))
      val () = checkString "sortMembers compares bytes"
                 ("0,A1,Z2,a3,\195\1694", show (sortMembers [("a", 3), ("\195\169", 4), ("Z", 2), ("", 0), ("A", 1)]))
      val () = check "sortMembers on an empty list" (null (sortMembers ([] : (string * int) list)))

      (* against the obvious quadratic definitions *)
      fun firsts [] = []
        | firsts ((k, v) :: rest) =
            (k, v) :: firsts (List.filter (fn (k', _) => k' <> k) rest)
      fun lasts kvs = List.rev (firsts (List.rev kvs))
      fun insertionSort kvs =
          let
            fun ins (kv, []) = [kv]
              | ins (kv as (k, _), (x as (k', _)) :: rest) =
                  if String.compare (k, k') = LESS then kv :: x :: rest
                  else x :: ins (kv, rest)
          in
            List.foldl ins [] kvs
          end
      val genMembers = Check.listOf (Check.tuple2 (Gen.key, Check.choose (0, 99)))
      val () = check "prop: dedupMembers and sortMembers match their definitions"
                 (Gen.holds 300
                    (Check.forAll genMembers show
                       (fn kvs =>
                          dedupMembers KeepFirst kvs = firsts kvs
                          andalso dedupMembers KeepLast kvs = lasts kvs
                          andalso sortMembers kvs = insertionSort kvs
                          andalso ((dedupMembers RejectDup kvs = kvs)
                                   handle DuplicateKey _ => firsts kvs <> kvs))))
      (* 60,000 members, every key twice: fine at n log n *)
      val many = List.tabulate (60000, fn i => ("key" ^ Int.toString (i mod 30000), i))
      val () = check "dedupMembers on 60,000 members"
                 (List.map #2 (dedupMembers KeepFirst many) = List.tabulate (30000, fn i => i)
                  andalso List.map #2 (dedupMembers KeepLast many)
                          = List.tabulate (30000, fn i => i + 30000))
    in () end

  (* ---- JsonUtil ---- *)
  fun runUtilTests () =
    let
      val doc = JObj [("name", JStr "x"), ("n", JInt 3), ("r", JReal 2.5),
                      ("ok", JBool true), ("none", JNull),
                      ("list", JArr [JInt 10, JInt 20, JInt 30]),
                      ("n", JInt 4), ("sub", JObj [("k", JStr "v")])]
      fun isSomeEq (SOME a, b) = U.equalOrdered (a, b)
        | isSomeEq (NONE, _) = false

      val () = check "get: first member with the key"
                 (isSomeEq (U.get doc "n", JInt 3) andalso isSomeEq (U.get doc "none", JNull))
      val () = check "get: missing key, and non-objects"
                 (not (isSome (U.get doc "missing")) andalso not (isSome (U.get doc ""))
                  andalso not (isSome (U.get (JArr [JInt 1]) "0"))
                  andalso not (isSome (U.get JNull "a")) andalso not (isSome (U.get (JObj []) "a")))
      val () = check "getAll: every member with the key, in order"
                 (ListPair.allEq U.equalOrdered (U.getAll doc "n", [JInt 3, JInt 4])
                  andalso null (U.getAll doc "missing") andalso null (U.getAll (JStr "n") "n"))
      val () = check "at: elements by index"
                 (isSomeEq (U.at (valOf (U.get doc "list")) 0, JInt 10)
                  andalso isSomeEq (U.at (valOf (U.get doc "list")) 2, JInt 30))
      val () = check "at: out of range, negative, and non-arrays"
                 (not (isSome (U.at (JArr [JInt 1]) 1)) andalso not (isSome (U.at (JArr [JInt 1]) ~1))
                  andalso not (isSome (U.at (JArr []) 0)) andalso not (isSome (U.at doc 0))
                  andalso not (isSome (U.at (JStr "abc") 0)))
      val () = checkStringList "keys: in member order, repeats included"
                 (["name", "n", "r", "ok", "none", "list", "n", "sub"], U.keys doc)
      val () = check "keys: empty object and non-objects"
                 (null (U.keys (JObj [])) andalso null (U.keys (JArr [JStr "a"])) andalso null (U.keys JNull))

      val () = check "asBool" (U.asBool (JBool true) = SOME true andalso U.asBool (JBool false) = SOME false
                               andalso U.asBool JNull = NONE andalso U.asBool (JInt 1) = NONE
                               andalso U.asBool (JStr "true") = NONE)
      val () = check "asString" (U.asString (JStr "") = SOME "" andalso U.asString (JStr "a") = SOME "a"
                                 andalso U.asString (JInt 1) = NONE andalso U.asString JNull = NONE)
      val big = IntInf.pow (10, 30)
      val () = check "asIntInf" (U.asIntInf (JInt big) = SOME big andalso U.asIntInf (JInt ~1) = SOME ~1
                                 andalso U.asIntInf (JReal 1.0) = NONE andalso U.asIntInf (JStr "1") = NONE)
      fun realIs (SOME r, x) = sameReal (r, x)
        | realIs (NONE, _) = false
      val () = check "asReal: JReal as it is, JInt converted"
                 (realIs (U.asReal (JReal 2.5), 2.5) andalso realIs (U.asReal (JInt 3), 3.0)
                  andalso realIs (U.asReal (JInt ~7), ~7.0) andalso realIs (U.asReal (JInt 0), 0.0)
                  andalso not (isSome (U.asReal (JStr "1"))) andalso not (isSome (U.asReal JNull)))
      val p53 = IntInf.pow (2, 53)
      val r53 = Gen.double (1.0, 53)
      val () = check "asReal: rounds to nearest, ties to even"
                 (realIs (U.asReal (JInt p53), r53)
                  andalso realIs (U.asReal (JInt (p53 + 1)), r53)            (* tie, down to even *)
                  andalso realIs (U.asReal (JInt (p53 + 2)), r53 + 2.0)
                  andalso realIs (U.asReal (JInt (p53 + 3)), r53 + 4.0)      (* tie, up to even *)
                  andalso realIs (U.asReal (JInt (~ (p53 + 3))), ~ (r53 + 4.0))
                  andalso realIs (U.asReal (JInt (IntInf.pow (2, 60) + 129)), Gen.double (1.0, 60) + 256.0)
                  andalso realIs (U.asReal (JInt (IntInf.pow (10, 22))), Gen.pow10 22))
      val maxReal = Gen.realOf (IntInf.pow (2, 53) - 1, 971)
      val maxInt = (IntInf.pow (2, 53) - 1) * IntInf.pow (2, 971)
      val () = check "asReal: the largest finite real, and NONE beyond it"
                 (realIs (U.asReal (JInt maxInt), maxReal)
                  andalso realIs (U.asReal (JInt (maxInt + IntInf.pow (2, 969))), maxReal)
                  andalso not (isSome (U.asReal (JInt (maxInt + IntInf.pow (2, 970)))))
                  andalso not (isSome (U.asReal (JInt (IntInf.pow (2, 1024)))))
                  andalso not (isSome (U.asReal (JInt (~ (IntInf.pow (10, 400)))))))
      val () = check "prop: asReal is exact on integers a real can hold"
                 (Gen.holds 200
                    (Check.forAll (Check.tuple2 (Gen.bits52, Check.choose (0, 900)))
                       (fn (m, e) => IntInf.toString m ^ "*2^" ^ Int.toString e)
                       (fn (m, e) => realIs (U.asReal (JInt (m * IntInf.pow (2, e))),
                                             Gen.realOf (m, e)))))
      val () = check "asArray / asObject"
                 ((case U.asArray (JArr [JInt 1]) of SOME [JInt 1] => true | _ => false)
                  andalso (case U.asArray (JArr []) of SOME [] => true | _ => false)
                  andalso not (isSome (U.asArray (JObj []))) andalso not (isSome (U.asArray JNull))
                  andalso (case U.asObject (JObj [("a", JNull)]) of SOME [("a", JNull)] => true | _ => false)
                  andalso (case U.asObject (JObj []) of SOME [] => true | _ => false)
                  andalso not (isSome (U.asObject (JArr []))) andalso not (isSome (U.asObject (JStr "{}"))))
      val () = checkStringList "typeName"
                 (["null", "boolean", "number", "number", "string", "array", "object"],
                  List.map U.typeName [JNull, JBool false, JInt 1, JReal 1.5, JStr "", JArr [], JObj []])

      (* equal *)
      val nan = 0.0 / 0.0
      val () = check "equal: scalars"
                 (U.equal (JNull, JNull) andalso U.equal (JBool true, JBool true)
                  andalso not (U.equal (JBool true, JBool false))
                  andalso U.equal (JStr "a", JStr "a") andalso not (U.equal (JStr "a", JStr "A"))
                  andalso not (U.equal (JNull, JBool false)) andalso not (U.equal (JStr "1", JInt 1))
                  andalso not (U.equal (JArr [], JObj [])) andalso not (U.equal (JNull, JArr [])))
      val () = check "equal: an integer and a real that are the same number"
                 (U.equal (JInt 1, JReal 1.0) andalso U.equal (JReal 1.0, JInt 1)
                  andalso U.equal (JInt 0, JReal ~0.0) andalso U.equal (JReal 0.0, JReal ~0.0)
                  andalso U.equal (JInt ~3, JReal ~3.0)
                  andalso not (U.equal (JInt 1, JReal 1.5)) andalso not (U.equal (JInt 1, JReal 2.0))
                  andalso U.equal (JInt (IntInf.pow (10, 22)), JReal (Gen.pow10 22))
                  andalso U.equal (JInt maxInt, JReal maxReal))
      val () = check "equal: integer against real is exact, not rounded"
                 (U.equal (JInt p53, JReal r53)
                  andalso not (U.equal (JInt (p53 + 1), JReal r53))
                  andalso not (U.equal (JReal r53, JInt (p53 + 1)))
                  andalso not (U.equal (JInt (IntInf.pow (10, 400)), JReal (1.0 / 0.0))))
      val () = check "equal: NaN equals nothing, infinities equal themselves"
                 (not (U.equal (JReal nan, JReal nan)) andalso not (U.equal (JInt 0, JReal nan))
                  andalso U.equal (JReal (1.0 / 0.0), JReal (1.0 / 0.0))
                  andalso not (U.equal (JReal (1.0 / 0.0), JReal (~1.0 / 0.0))))
      val () = check "equal: arrays are ordered"
                 (U.equal (JArr [JInt 1, JInt 2], JArr [JInt 1, JReal 2.0])
                  andalso not (U.equal (JArr [JInt 1, JInt 2], JArr [JInt 2, JInt 1]))
                  andalso not (U.equal (JArr [JInt 1], JArr [JInt 1, JInt 1]))
                  andalso U.equal (JArr [], JArr []))
      val () = check "equal: objects ignore member order, at every depth"
                 (U.equal (JObj [("a", JInt 1), ("b", JObj [("x", JNull), ("y", JInt 2)])],
                           JObj [("b", JObj [("y", JReal 2.0), ("x", JNull)]), ("a", JInt 1)])
                  andalso not (U.equal (JObj [("a", JInt 1)], JObj [("a", JInt 2)]))
                  andalso not (U.equal (JObj [("a", JInt 1)], JObj [("b", JInt 1)]))
                  andalso not (U.equal (JObj [("a", JInt 1)], JObj [("a", JInt 1), ("b", JInt 2)]))
                  andalso U.equal (JObj [], JObj []))
      val () = check "equal: repeated keys compare value by value in order"
                 (U.equal (JObj [("a", JInt 1), ("b", JInt 0), ("a", JInt 2)],
                           JObj [("a", JInt 1), ("a", JInt 2), ("b", JInt 0)])
                  andalso not (U.equal (JObj [("a", JInt 1), ("a", JInt 2)],
                                        JObj [("a", JInt 2), ("a", JInt 1)]))
                  andalso not (U.equal (JObj [("a", JInt 1), ("a", JInt 1)], JObj [("a", JInt 1)])))

      (* equalOrdered *)
      val () = check "equalOrdered: member order and number constructor matter"
                 (U.equalOrdered (doc, doc)
                  andalso not (U.equalOrdered (JInt 1, JReal 1.0))
                  andalso not (U.equalOrdered (JObj [("a", JInt 1), ("b", JInt 2)],
                                               JObj [("b", JInt 2), ("a", JInt 1)]))
                  andalso U.equalOrdered (JReal 0.0, JReal ~0.0)
                  andalso not (U.equalOrdered (JReal nan, JReal nan))
                  andalso not (U.equalOrdered (JArr [JInt 1], JArr [JInt 1, JInt 2]))
                  andalso not (U.equalOrdered (JObj [("a", JNull)], JObj [("a", JNull), ("a", JNull)])))

      (* compare *)
      val ladder =
          [ JNull, JBool false, JBool true, JInt ~5, JInt 0, JInt big
          , JReal (~1.0 / 0.0), JReal ~1.5, JReal 0.0, JReal 2.5, JReal (1.0 / 0.0), JReal nan
          , JStr "", JStr "A", JStr "a", JStr "ab", JStr "b"
          , JArr [], JArr [JNull], JArr [JNull, JNull], JArr [JBool false], JArr [JInt 1]
          , JObj [], JObj [("a", JInt 1)], JObj [("a", JInt 1), ("a", JInt 0)]
          , JObj [("a", JInt 2)], JObj [("b", JNull)] ]
      fun strictlyRising (x :: (rest as y :: _)) =
            U.compare (x, y) = LESS andalso U.compare (y, x) = GREATER andalso strictlyRising rest
        | strictlyRising _ = true
      val () = check "compare: the documented order" (strictlyRising ladder)
      val () = check "compare: every pair of the ladder agrees with its position"
                 (let
                    val indexed = ListPair.zip (ladder, List.tabulate (List.length ladder, fn i => i))
                  in
                    List.all (fn (x, i) =>
                      List.all (fn (y, j) => U.compare (x, y) = Int.compare (i, j)) indexed) indexed
                  end)
      val () = check "compare: NaN equals itself and 0.0 equals -0.0"
                 (U.compare (JReal nan, JReal nan) = EQUAL
                  andalso U.compare (JReal 0.0, JReal ~0.0) = EQUAL
                  andalso U.compare (JInt 1, JReal 1.0) = LESS)
      val () = check "prop: compare is EQUAL exactly when equalOrdered, and antisymmetric"
                 (Gen.holds 300
                    (Check.forAll (Check.tuple2 (Gen.json, Gen.json))
                       (fn (a, b) => P.toString a ^ " / " ^ P.toString b)
                       (fn (a, b) =>
                          let
                            fun flip LESS = GREATER | flip GREATER = LESS | flip EQUAL = EQUAL
                          in
                            (U.compare (a, b) = EQUAL) = U.equalOrdered (a, b)
                            andalso U.compare (a, b) = flip (U.compare (b, a))
                            andalso U.compare (a, a) = EQUAL andalso U.equalOrdered (a, a)
                            andalso U.equal (a, a)
                            andalso (not (U.equalOrdered (a, b)) orelse U.equal (a, b))
                          end)))
      val () = check "prop: compare is transitive"
                 (Gen.holds 300
                    (Check.forAll (Check.tuple3 (Gen.json, Gen.json, Gen.json))
                       (fn (a, _, _) => P.toString a)
                       (fn (a, b, c) =>
                          let
                            (* sort the three, then the ends must be in order *)
                            fun le (x, y) = U.compare (x, y) <> GREATER
                            val (a, b) = if le (a, b) then (a, b) else (b, a)
                            val (b, c) = if le (b, c) then (b, c) else (c, b)
                            val (a, b) = if le (a, b) then (a, b) else (b, a)
                          in
                            le (a, b) andalso le (b, c) andalso le (a, c)
                          end)))
      val () = check "prop: equal ignores member order and number constructor"
                 (Gen.holds 300
                    (Check.forAll Gen.json P.toString
                       (fn v =>
                          let
                            (* every object's members sorted (which keeps repeats of
                               a key in order), every integer a real can hold made one *)
                            fun shuffle (JObj kvs) = JObj (sortMembers kvs)
                              | shuffle (j as JInt n) =
                                  if IntInf.abs n < IntInf.pow (2, 53)
                                  then JReal (if n < 0 then ~ (Gen.realOf (~n, 0))
                                              else Gen.realOf (n, 0))
                                  else j
                              | shuffle other = other
                            val w = U.map shuffle v
                          in
                            U.equal (v, w) andalso U.equal (w, v)
                          end)))

      (* insert / remove *)
      fun showObj j = P.toString j
      val obj = JObj [("a", JInt 1), ("b", JInt 2), ("a", JInt 3)]
      val () = checkString "insert: a new key goes at the end"
                 ("{\"a\":1,\"b\":2,\"a\":3,\"c\":true}", showObj (U.insert ("c", JBool true) obj))
      val () = checkString "insert: an existing key keeps its place and loses its repeats"
                 ("{\"a\":9,\"b\":2}", showObj (U.insert ("a", JInt 9) obj))
      val () = checkString "insert: into an empty object" ("{\"k\":null}", showObj (U.insert ("k", JNull) (JObj [])))
      val () = checkString "insert: a non-object is returned unchanged" ("[1]", showObj (U.insert ("k", JNull) (JArr [JInt 1])))
      val () = checkString "remove: every member with the key"
                 ("{\"b\":2}", showObj (U.remove "a" obj))
      val () = checkString "remove: a missing key changes nothing"
                 ("{\"a\":1,\"b\":2,\"a\":3}", showObj (U.remove "zz" obj))
      val () = checkString "remove: a non-object is returned unchanged" ("\"a\"", showObj (U.remove "a" (JStr "a")))
      val () = check "prop: get after insert, and after remove"
                 (Gen.holds 200
                    (Check.forAll (Check.tuple3 (Gen.json, Gen.key, Gen.json))
                       (fn (o', k, _) => P.toString o' ^ " " ^ k)
                       (fn (o', k, v) =>
                          case o' of
                              JObj _ =>
                                isSomeEq (U.get (U.insert (k, v) o') k, v)
                                andalso List.length (U.getAll (U.insert (k, v) o') k) = 1
                                andalso not (isSome (U.get (U.remove k o') k))
                            | _ => U.equalOrdered (U.insert (k, v) o', o')
                                   andalso U.equalOrdered (U.remove k o', o'))))

      (* merge *)
      fun merged (a, b) = showObj (U.merge (valOf (parsed lenient a), valOf (parsed lenient b)))
      val () = checkString "merge: right wins, left order kept, new keys appended"
                 ("{\"a\":1,\"b\":20,\"c\":3,\"d\":40}",
                  merged ("{\"a\":1,\"b\":2,\"c\":3}", "{\"d\":40,\"b\":20}"))
      val () = checkString "merge: nested objects merge key by key"
                 ("{\"x\":{\"p\":1,\"q\":{\"r\":0,\"s\":2},\"t\":3},\"y\":[9]}",
                  merged ("{\"x\":{\"p\":1,\"q\":{\"r\":1}},\"y\":[1,2]}",
                          "{\"x\":{\"q\":{\"r\":0,\"s\":2},\"t\":3},\"y\":[9]}"))
      val () = checkString "merge: an object against a non-object gives the right side"
                 ("[1]|{\"a\":1}|null|2",
                  String.concatWith "|"
                    [merged ("{\"a\":1}", "[1]"), merged ("[1]", "{\"a\":1}"),
                     merged ("{\"a\":{\"b\":1}}", "null"), merged ("1", "2")])
      val () = checkString "merge: with an empty object"
                 ("{\"a\":1}|{\"a\":1}|{}",
                  String.concatWith "|" [merged ("{}", "{\"a\":1}"), merged ("{\"a\":1}", "{}"),
                                         merged ("{}", "{}")])
      val () = checkString "merge: a key repeated on one side counts as its last member"
                 ("{\"b\":0,\"a\":{\"y\":2,\"z\":3}}",
                  merged ("{\"a\":1,\"b\":0,\"a\":{\"y\":2}}", "{\"a\":7,\"a\":{\"z\":3}}"))
      val () = check "prop: merge with itself and with {} is the identity (keys distinct)"
                 (Gen.holds 200
                    (Check.forAll Gen.json P.toString
                       (fn v =>
                          let val v = U.dedupKeys KeepLast v
                          in U.equalOrdered (U.merge (v, v), v)
                             andalso (case v of
                                          JObj _ => U.equalOrdered (U.merge (v, JObj []), v)
                                                    andalso U.equalOrdered (U.merge (JObj [], v), v)
                                        | _ => true)
                          end)))

      (* sortKeys / dedupKeys *)
      val messy = valOf (parsed lenient "{\"b\":[{\"z\":1,\"y\":2,\"z\":3}],\"a\":{\"d\":1,\"c\":2},\"b\":0}")
      val () = checkString "sortKeys: every object, at every depth, repeats in order"
                 ("{\"a\":{\"c\":2,\"d\":1},\"b\":[{\"y\":2,\"z\":1,\"z\":3}],\"b\":0}",
                  showObj (U.sortKeys messy))
      val () = checkString "sortKeys: scalars and arrays are left alone"
                 ("[3,1,2]|\"b\"", showObj (U.sortKeys (JArr [JInt 3, JInt 1, JInt 2])) ^ "|" ^ showObj (U.sortKeys (JStr "b")))
      val () = checkString "dedupKeys KeepFirst, at every depth"
                 ("{\"b\":[{\"z\":1,\"y\":2}],\"a\":{\"d\":1,\"c\":2}}", showObj (U.dedupKeys KeepFirst messy))
      val () = checkString "dedupKeys KeepLast, at every depth"
                 ("{\"a\":{\"d\":1,\"c\":2},\"b\":0}", showObj (U.dedupKeys KeepLast messy))
      val () = check "dedupKeys KeepAll changes nothing" (U.equalOrdered (U.dedupKeys KeepAll messy, messy))
      val () = check "dedupKeys RejectDup raises DuplicateKey"
                 ((ignore (U.dedupKeys RejectDup messy); false) handle DuplicateKey k => k = "z")
      val () = check "dedupKeys RejectDup returns a duplicate-free value unchanged"
                 (let val clean = JObj [("a", JObj [("a", JInt 1), ("b", JArr [])]), ("b", JNull)]
                  in U.equalOrdered (U.dedupKeys RejectDup clean, clean) end
                  handle DuplicateKey _ => false)
      val () = check "prop: the parser's duplicate policy is dedupKeys of what parseJson gives"
                 (Gen.holds 200
                    (Check.forAll Gen.json P.toString
                       (fn v =>
                          let val src = P.toString v
                          in List.all (fn p => same (parsed (withDups p) src, U.dedupKeys p v))
                                      [KeepAll, KeepFirst, KeepLast]
                             andalso (case parsed (withDups RejectDup) src of
                                          SOME w => U.equalOrdered (w, v)
                                                    andalso U.equalOrdered (U.dedupKeys KeepFirst v, v)
                                        | NONE => not (U.equalOrdered (U.dedupKeys KeepFirst v, v)))
                          end)))
      val () = check "prop: sortKeys is idempotent and equal to its input"
                 (Gen.holds 200
                    (Check.forAll Gen.json P.toString
                       (fn v =>
                          let val s = U.sortKeys v
                          in U.equalOrdered (U.sortKeys s, s) andalso U.equal (s, v)
                             andalso P.toString s = P.toStringWith
                                  {indent = NONE, sortKeys = true, asciiOnly = false,
                                   escapeSlash = false, nonFinite = P.AsNull, shortReals = false} v
                          end)))

      (* map / fold *)
      val tree = JArr [JInt 1, JObj [("a", JInt 2), ("b", JArr [JInt 3, JStr "s"])], JInt 4]
      val () = checkString "map: applied bottom-up to every node"
                 ("[2,{\"a\":3,\"b\":[4,\"s\"]},5]",
                  showObj (U.map (fn JInt n => JInt (n + 1) | other => other) tree))
      val () = checkString "map: a container is seen after its children"
                 ("3",
                  showObj (U.map (fn JArr xs => JInt (IntInf.fromInt (List.length xs))
                                   | JObj kvs => JArr (List.map #2 kvs)
                                   | other => other) tree))
      val () = check "map with the identity rebuilds an equal tree"
                 (U.equalOrdered (U.map (fn j => j) doc, doc))
      val () = checkString "fold: a container before its children, left to right"
                 ("array number object number array number string number",
                  String.concatWith " " (List.rev (U.fold (fn (j, acc) => U.typeName j :: acc) [] tree)))
      val () = check "fold: on a scalar and on empty containers"
                 (U.fold (fn (_, n) => n + 1) 0 JNull = 1
                  andalso U.fold (fn (_, n) => n + 1) 0 (JArr []) = 1
                  andalso U.fold (fn (_, n) => n + 1) 0 (JObj []) = 1)
      val () = check "fold: sums the integers of a tree"
                 (U.fold (fn (JInt n, acc) => acc + n | (_, acc) => acc) (0 : IntInf.int) tree = 10)
    in () end

  (* ---- JsonPretty.realToString ---- *)

  (* An independent check, in exact integer arithmetic, that `text` is a
     shortest decimal inside the rounding interval of f * 2^e, and the one
     closest to it among its neighbours of the same length. *)
  local
    fun pow (b : IntInf.int, k) = IntInf.pow (b, k)
    (* a decimal D * 10^E against a binary N * 2^P *)
    fun cmp ((d, e10), (n, p2)) =
        IntInf.compare (d * pow (10, Int.max (e10, 0)) * pow (2, Int.max (~p2, 0)),
                        n * pow (2, Int.max (p2, 0)) * pow (10, Int.max (~e10, 0)))
    (* |D * 10^E - f * 2^e|, scaled by a factor common to every candidate
       with the same E *)
    fun distance ((d, e10), (f, e)) =
        IntInf.abs (d * pow (10, Int.max (e10, 0)) * pow (2, Int.max (~e, 0))
                    - f * pow (2, Int.max (e, 0)) * pow (10, Int.max (~e10, 0)))

    (* Read back the text of a positive real: digits D and exponent E, with
       D free of trailing zeros. *)
    fun decimal (text : string) : IntInf.int * int =
        let
          val (mant, ex) =
              case String.fields (fn c => c = #"e") text of
                  [m, x] => (m, valOf (Int.fromString
                                         (if String.sub (x, 0) = #"+"
                                          then String.extract (x, 1, NONE)
                                          else "~" ^ String.extract (x, 1, NONE))))
                | _ => (text, 0)
          val (whole, frac) =
              case String.fields (fn c => c = #".") mant of
                  [w, f] => (w, f)
                | _ => (mant, "")
          fun strip (d : IntInf.int, e) =
              if d <> 0 andalso d mod 10 = 0 then strip (d div 10, e + 1) else (d, e)
        in
          strip (valOf (IntInf.fromString (whole ^ frac)), ex - String.size frac)
        end
  in
    fun isShortest (f : IntInf.int, e : int, text : string) : bool =
        let
          val (d, e10) = decimal text
          val even = f mod 2 = 0
          val boundary = f = Gen.two52 andalso e > ~1074
          val low = if boundary then (4 * f - 1, e - 2) else (2 * f - 1, e - 1)
          val high = (2 * f + 1, e - 1)
          fun inside c =
              let val a = cmp (c, low) and b = cmp (c, high)
              in if even then a <> LESS andalso b <> GREATER
                 else a = GREATER andalso b = LESS
              end
          val shorter = d < 10 orelse
                        (not (inside (d div 10, e10 + 1))
                         andalso not (inside (d div 10 + 1, e10 + 1)))
          val mine = distance ((d, e10), (f, e))
          (* a neighbour inside the interval is no nearer, and wins an exact
             tie only by being even *)
          fun noCloser c =
              not (inside c) orelse
              (case IntInf.compare (mine, distance (c, (f, e))) of
                   LESS => true
                 | EQUAL => d mod 2 = 0
                 | GREATER => false)
        in
          inside (d, e10) andalso shorter
          andalso noCloser (d - 1, e10) andalso noCloser (d + 1, e10)
        end
  end

  (* ---- reading reals: the nearest double, exactly ---- *)

  (* Is `r` (finite, >= 0) the double nearest D * 10^E, ties to even?
     Decided by comparing the decimal with the two midpoints around r in
     integer arithmetic, not by the division the reader uses. *)
  local
    fun pow (b : IntInf.int, k) = IntInf.pow (b, k)
    fun cmp ((d, e10), (n, p2)) =
        IntInf.compare (d * pow (10, Int.max (e10, 0)) * pow (2, Int.max (~p2, 0)),
                        n * pow (2, Int.max (p2, 0)) * pow (10, Int.max (~e10, 0)))
    (* exact (f, e) of a positive real, by halving and doubling *)
    fun decompose (x : real) : IntInf.int * int =
        let
          val t26 = Gen.double (1.0, 26)
          val t52 = Gen.double (1.0, 52)
          val t53 = Gen.double (1.0, 53)
          fun down (x, e) = if x >= t53 then down (x / 2.0, e + 1) else (x, e)
          fun up (x, e) = if x < t52 andalso e > ~1074 then up (x * 2.0, e - 1) else (x, e)
          val (m, e) = up (down (x, 0))
          val hi = Real.realFloor (m / t26)
          val lo = m - hi * t26
        in
          (IntInf.fromInt (Real.floor hi) * 67108864 + IntInf.fromInt (Real.floor lo), e)
        end
  in
    fun isNearest ((d, e10) : IntInf.int * int, r : real) : bool =
        if Real.== (r, 0.0) then cmp ((d, e10), (1, ~1075)) <> GREATER
        else
          let
            val (f, e) = decompose r
            val boundary = f = Gen.two52 andalso e > ~1074
            val low = if boundary then (4 * f - 1, e - 2) else (2 * f - 1, e - 1)
            val high = (2 * f + 1, e - 1)
            val a = cmp ((d, e10), low) and b = cmp ((d, e10), high)
          in
            if f mod 2 = 0 then a <> LESS andalso b <> GREATER
            else a = GREATER andalso b = LESS
          end
    (* at or above 2^1024 - 2^970 a decimal rounds out of range *)
    fun beyondRange (d, e10) = cmp ((d, e10), (pow (2, 54) - 1, 970)) <> LESS
  end

  fun runReaderTests () =
    let
      fun readBoth src =
          case (parseJson src, parseTextWith lenient src) of
              (CharParsec.Ok (JReal a), Parsed (JReal b)) =>
                if sameReal (a, b) then SOME a else NONE
            | _ => NONE
      fun rejectedByBoth src =
          not (isSome (viaParsec src)) andalso not (isSome (parsed lenient src))
      fun reads name (src, expected) =
          check ("reads " ^ name)
                (case readBoth src of SOME r => sameReal (r, expected) | NONE => false)
      val p53 = IntInf.pow (2, 53)
      val r53 = Gen.double (1.0, 53)

      (* decimals a platform reader gets wrong *)
      val () = reads "3.839223843572815e-239 as the double below 2^-792 (MLton read 2^-792)"
                     ("3.839223843572815e-239", Gen.realOf (p53 - 1, ~845))
      val () = reads "9.850501549098619e+114 as the double below 2^382"
                     ("9.850501549098619e+114", Gen.realOf (p53 - 1, 329))
      val () = reads "3.30549809592671454e185 (Poly/ML 5.9.2 was one unit low)"
                     ("3.30549809592671454e185", Gen.realOf (5474183569943435, 564))
      val () = reads "2.220446049250313e-16 as 2^-52 (Poly/ML 5.9.2 read half)"
                     ("2.220446049250313e-16", Gen.halve (1.0, 52))
      (* halfway cases round to even; anything past halfway rounds up *)
      val () = reads "2^53 + 1 down to 2^53" ("9007199254740993.0", r53)
      val () = reads "2^53 + 3 up to 2^53 + 4" ("9007199254740995.0", r53 + 4.0)
      val () = reads "just above 2^53 + 1 up to 2^53 + 2"
                     ("9007199254740993.00000000000000000001", r53 + 2.0)
      val () = reads "just below 2^53 + 3 down to 2^53 + 2"
                     ("9007199254740994.99999999999999999999", r53 + 2.0)
      val () = reads "the same halfway case written with an exponent"
                     ("0.9007199254740993e16", r53)
      (* the ends of the range *)
      val maxReal = Gen.realOf (p53 - 1, 971)
      val limit = (p53 * 2 - 1) * IntInf.pow (2, 970)         (* 2^1024 - 2^970 *)
      val () = reads "the largest real" ("1.7976931348623157e308", maxReal)
      val () = reads "a decimal just under the rounding limit as the largest real"
                     (IntInf.toString (limit - 1) ^ ".999", maxReal)
      val () = check "the rounding limit itself, 2^1024 - 2^970, is out of range"
                     (rejectedByBoth (IntInf.toString limit ^ ".0")
                      andalso rejectedByBoth "1.7976931348623159e308"
                      andalso rejectedByBoth "-1.7976931348623159e308")
      val least = Gen.halve (1.0, 1074)
      val () = reads "the least subnormal" ("5e-324", least)
      val () = reads "just under half the least subnormal as zero"
                     ("2.4703282292062327e-324", 0.0)
      val () = reads "just over half the least subnormal as the least subnormal"
                     ("2.4703282292062328e-324", least)
      val () = reads "1.5 times the least subnormal, rounded up to twice it"
                     ("7.4109846876186982e-324", least * 2.0)
      val () = reads "the least normal" ("2.2250738585072014e-308", Gen.halve (1.0, 1022))
      val () = reads "the greatest subnormal"
                     ("2.225073858507201e-308", Gen.realOf (Gen.two52 - 1, ~1074))
      (* zero keeps its sign; long runs of zeros cost nothing *)
      val () = reads "-0.0 as negative zero" ("-0.0", ~0.0)
      val () = reads "-1e-999 as negative zero" ("-1e-999", ~0.0)
      val () = reads "0.000e999999999 as zero" ("0.000e999999999", 0.0)
      val zeros400 = CharVector.tabulate (400, fn _ => #"0")
      val () = reads "0.<400 zeros>1e400 as 0.1" ("0." ^ zeros400 ^ "1e400", 1.0 / 10.0)
      val () = reads "1<400 zeros>.0e-400 as 1" ("1" ^ zeros400 ^ ".0e-400", 1.0)
      val () = reads "25e-1 as 2.5, 0.25e1 as 2.5"
                     ("25e-1", 5.0 / 2.0)
      val () = reads "0.25E+1 as 2.5" ("0.25E+1", 5.0 / 2.0)

      (* every double at a power of two, and the doubles either side of it,
         reads back bit for bit from both serializers' text *)
      val around =
          List.concat
            (List.tabulate (2046, fn i =>
               let val e = i - 1074
               in [Gen.realOf (Gen.two52, e), Gen.realOf (Gen.two52 + 1, e),
                   if e > ~1074 then Gen.realOf (p53 - 1, e - 1)
                   else Gen.realOf (Gen.two52 - 1, e)]
               end))
      fun backFrom print x =
          case readBoth (print x) of SOME y => sameReal (x, y) | NONE => false
      val () = check "realToString of 2^k and its two neighbours reads back, every k"
                     (List.all (backFrom P.realToString) around)
      val () = check "toString of 2^k and its two neighbours reads back, every k"
                     (List.all (backFrom (fn x => P.toString (JReal x))) around
                      andalso List.all (backFrom (fn x => P.toString (JReal x))) (List.map ~ around))

      (* random decimal text against the exact reference *)
      val digit = Check.charRange (#"0", #"9")
      val decimalText =
          Check.bind (Check.choose (1, 30)) (fn n =>
            Check.map2 (fn ds => fn (cut, ex) => (String.implode ds, cut mod (n + 1), ex))
                       (Check.listOfLen n digit)
                       (Check.tuple2 (Check.choose (0, 30),
                                      Check.frequency [(3, Check.choose (~345, 320)),
                                                       (2, Check.choose (~25, 25))])))
      fun textOf (ds, cut, ex) =
          let
            val whole = String.substring (ds, 0, cut)
            (* a JSON integer part: one digit at least, no leading zero *)
            val whole = case IntInf.fromString whole of
                            SOME v => IntInf.toString v
                          | NONE => "0"
          in
            whole ^ "." ^ String.extract (ds, cut, NONE) ^ "5e" ^ Int.toString ex
          end
          handle _ => "0.5e0"
      fun valueOf (ds, cut, ex) : IntInf.int * int =
          (valOf (IntInf.fromString (ds ^ "5")), ex - (String.size ds - cut) - 1)
      val () = check "prop: a real reads as the double nearest its decimal text"
                 (Gen.holds 3000
                    (Check.forAll decimalText textOf
                       (fn t =>
                          let val src = String.map (fn #"~" => #"-" | c => c) (textOf t)
                          in case readBoth src of
                                 SOME r => isNearest (valueOf t, r)
                               | NONE => rejectedByBoth src andalso beyondRange (valueOf t)
                          end)))
      val () = check "prop: toString of any real reads back bit for bit"
                 (Gen.holds 1000
                    (Check.forAll Gen.anyReal P.realToString
                       (fn x => backFrom (fn x => P.toString (JReal x)) x
                                orelse Real.== (x, 0.0))))
    in () end

  fun runRealTests () =
    let
      val r = P.realToString
      fun vec (expected, x) = checkString ("realToString " ^ expected) (expected, r x)
      val p = Gen.pow10
      val () = List.app vec
        [ ("0.1", 1.0 / 10.0)
        , ("0.3333333333333333", 1.0 / 3.0)
        , ("0.6666666666666666", 2.0 / 3.0)
        , ("0.30000000000000004", 1.0 / 10.0 + 2.0 / 10.0)
        , ("0.5", 1.0 / 2.0)
        , ("2.5", 5.0 / 2.0)
        , ("4.35", 435.0 / 100.0)
        , ("123.456", 123456.0 / 1000.0)
        , ("-1.5", ~3.0 / 2.0)
        , ("3.141592653589793", Gen.realOf (7074237752028440, ~51))
        , ("2.718281828459045", Gen.realOf (6121026514868073, ~51))
        , ("1.0", 1.0)
        , ("100.0", 100.0)
        , ("-7.0", ~7.0)
        , ("4294967296.0", Gen.double (1.0, 32))
        , ("9007199254740992.0", Gen.double (1.0, 53))    (* 2^53, also 2^53 + 1 *)
        , ("9007199254740992.0", Gen.double (1.0, 53) + 1.0)
        , ("9007199254740994.0", Gen.double (1.0, 53) + 2.0)
        , ("123456789012345680000.0", Gen.realOf (7535204407491802, 14))
        , ("100000000000000000000.0", p 20)
        , ("1e+21", p 21)
        , ("1e+22", p 22)
        , ("1e+23", p 22 * 10.0)
        , ("8.41e+21", 841.0 * p 19)
        , ("0.000001", 1.0 / p 6)
        , ("0.0000015", 15.0 / p 7)
        , ("1e-7", 1.0 / p 7)
        , ("1.5e-7", 15.0 / p 8)
        , ("2.220446049250313e-16", Gen.halve (1.0, 52))                 (* epsilon *)
        , ("2.2250738585072014e-308", Gen.halve (1.0, 1022))             (* least normal *)
        , ("2.225073858507201e-308", Gen.realOf (Gen.two52 - 1, ~1074))  (* greatest subnormal *)
        (* exact ties between two shortest texts go to the even digit *)
        , ("562949953421312.2", Gen.double (1.0, 49) + 1.0 / 4.0)
        , ("-562949953421312.2", ~ (Gen.double (1.0, 49) + 1.0 / 4.0))
        , ("2.9802322387695312e-8", Gen.halve (1.0, 25))
        , ("5e-324", Gen.halve (1.0, 1074))                              (* least subnormal *)
        , ("1e-323", Gen.halve (1.0, 1073))
        , ("1.7976931348623157e+308", Gen.realOf (IntInf.pow (2, 53) - 1, 971))
        , ("-1.7976931348623157e+308", ~ (Gen.realOf (IntInf.pow (2, 53) - 1, 971)))
        , ("0.0", 0.0)
        , ("-0.0", ~0.0)
        , ("Infinity", 1.0 / 0.0)
        , ("-Infinity", ~1.0 / 0.0)
        , ("NaN", 0.0 / 0.0) ]

      fun showFE (f, e) = IntInf.toString f ^ "*2^" ^ Int.toString e
      val () = check "prop: realToString is a shortest decimal in the rounding interval"
                 (Gen.holds 1000
                    (Check.forAll Gen.mantExp showFE
                       (fn (f, e) => isShortest (f, e, r (Gen.realOf (f, e))))))
      val () = check "every power of two prints a shortest decimal"
                 (List.all (fn e => isShortest (Gen.two52, e, r (Gen.realOf (Gen.two52, e))))
                           (List.tabulate (2046, fn i => i - 1074)))
      val () = check "every power of ten up to 1e22 prints its own digits"
                 (List.all (fn k => r (p k) = (if k <= 20 then "1" ^ CharVector.tabulate (k, fn _ => #"0") ^ ".0"
                                               else "1e+" ^ Int.toString k))
                           (List.tabulate (23, fn k => k)))
      val () = check "integers below 2^53 print exactly, with .0"
                 (List.all (fn n => r (Gen.realOf (n, 0)) = IntInf.toString n ^ ".0")
                           [1, 2, 9, 10, 11, 99, 100, 101, 12345, 999999, 1000000,
                            123456789012, 4503599627370496, 9007199254740991])
      (* the text is a JSON real that reads back as the same real *)
      fun readsBack x =
          case parseJson (r x) of
              CharParsec.Ok (JReal y) => sameReal (x, y)
            | _ => false
      val () = check "the fixed vectors read back bit for bit"
                 (List.all readsBack
                    [1.0 / 10.0, 1.0 / 3.0, 2.0 / 3.0, 435.0 / 100.0, 1.0, ~7.0, 0.0, ~0.0,
                     p 21, 1.0 / p 7, 15.0 / p 8, Gen.double (1.0, 53), Gen.halve (1.0, 52),
                     Gen.halve (1.0, 1022), Gen.halve (1.0, 1074),
                     Gen.realOf (IntInf.pow (2, 53) - 1, 971)])
      val () = check "prop: parse (realToString x) is x, bit for bit"
                 (Gen.holds 1000 (Check.forAll Gen.anyReal r readsBack))
      val () = check "prop: realToString never prints an integer-looking number"
                 (Gen.holds 300
                    (Check.forAll Gen.anyReal r
                       (fn x => let val t = r x
                                in CharVector.exists (fn c => c = #"." orelse c = #"e") t end)))
      val sample = Check.sampleN 2000 Check.defaultSeed Gen.anyReal
      val () = check ("realToString digest of 2000 reals: " ^ digest (List.map r sample)) true
    in () end

  (* ---- JsonPretty.toStringWith, and the rewritten serializers ---- *)

  (* The serializers as they were before they were rewritten to build their
     output in one pass; the new ones must give the same bytes. *)
  fun refEscape s = String.concat (List.map P.escapeChar (String.explode s))
  fun refQuote s = "\"" ^ refEscape s ^ "\""
  fun refToString json =
      case json of
          JNull => "null"
        | JBool b => if b then "true" else "false"
        | JInt _ => P.numStr json
        | JReal _ => P.numStr json
        | JStr s => refQuote s
        | JArr xs => "[" ^ String.concatWith "," (List.map refToString xs) ^ "]"
        | JObj kvs =>
            "{" ^ String.concatWith ","
                    (List.map (fn (k, v) => refQuote k ^ ":" ^ refToString v) kvs)
            ^ "}"
  fun refToStringIndent n json =
      let
        val pad = CharVector.tabulate (Int.max (0, n), fn _ => #" ")
        fun indent depth = String.concat (List.tabulate (depth, fn _ => pad))
        fun go depth json =
            case json of
                JNull => "null"
              | JBool b => if b then "true" else "false"
              | JInt _ => P.numStr json
              | JReal _ => P.numStr json
              | JStr s => refQuote s
              | JArr [] => "[]"
              | JObj [] => "{}"
              | JArr xs =>
                  let
                    val inner = indent (depth + 1)
                    val items = List.map (fn v => inner ^ go (depth + 1) v) xs
                  in
                    "[\n" ^ String.concatWith ",\n" items ^ "\n" ^ indent depth ^ "]"
                  end
              | JObj kvs =>
                  let
                    val inner = indent (depth + 1)
                    val items =
                        List.map (fn (k, v) => inner ^ refQuote k ^ ": " ^ go (depth + 1) v) kvs
                  in
                    "{\n" ^ String.concatWith ",\n" items ^ "\n" ^ indent depth ^ "}"
                  end
      in
        go 0 json
      end

  val base : P.options = P.defaultOptions
  fun opt {indent, sortKeys, asciiOnly, escapeSlash, nonFinite, shortReals} : P.options =
      {indent = indent, sortKeys = sortKeys, asciiOnly = asciiOnly,
       escapeSlash = escapeSlash, nonFinite = nonFinite, shortReals = shortReals}
  val sorted = opt {indent = NONE, sortKeys = true, asciiOnly = false, escapeSlash = false,
                    nonFinite = P.AsNull, shortReals = false}
  val ascii = opt {indent = NONE, sortKeys = false, asciiOnly = true, escapeSlash = false,
                   nonFinite = P.AsNull, shortReals = false}
  val slash = opt {indent = NONE, sortKeys = false, asciiOnly = false, escapeSlash = true,
                   nonFinite = P.AsNull, shortReals = false}
  val raising = opt {indent = NONE, sortKeys = false, asciiOnly = false, escapeSlash = false,
                     nonFinite = P.Raise, shortReals = false}
  val short = opt {indent = NONE, sortKeys = false, asciiOnly = false, escapeSlash = false,
                   nonFinite = P.AsNull, shortReals = true}
  fun indented n = opt {indent = SOME n, sortKeys = false, asciiOnly = false, escapeSlash = false,
                        nonFinite = P.AsNull, shortReals = false}

  fun runSerializerTests () =
    let
      val () = check "defaultOptions"
                 (not (isSome (#indent base)) andalso not (#sortKeys base)
                  andalso not (#asciiOnly base) andalso not (#escapeSlash base)
                  andalso not (#shortReals base)
                  andalso (case #nonFinite base of P.AsNull => true | P.Raise => false))

      (* same bytes as before the rewrite *)
      val () = check "prop: toString is byte-identical to the earlier serializer"
                 (Gen.holds 500 (Check.forAll Gen.json refToString
                                   (fn v => P.toString v = refToString v)))
      val () = check "prop: toStringIndent is byte-identical to the earlier serializer"
                 (Gen.holds 300
                    (Check.forAll (Check.tuple2 (Gen.json, Check.choose (~2, 5)))
                       (fn (v, _) => refToString v)
                       (fn (v, n) => P.toStringIndent n v = refToStringIndent n v)))
      val () = check "prop: toStringWith defaultOptions is toString, indent = SOME n is toStringIndent n"
                 (Gen.holds 300
                    (Check.forAll (Check.tuple2 (Gen.json, Check.choose (~2, 5)))
                       (fn (v, _) => refToString v)
                       (fn (v, n) => P.toStringWith base v = P.toString v
                                     andalso P.toStringWith (indented n) v = P.toStringIndent n v)))
      val () = check "prop: escapeString is byte-identical to escaping each character"
                 (Gen.holds 500 (Check.forAll Gen.text String.toString
                                   (fn s => P.escapeString s = refEscape s
                                            andalso P.quote s = refQuote s)))
      val allBytes = CharVector.tabulate (256, Char.chr)
      val () = check "escapeString: all 256 bytes, and strings needing no escape"
                 (P.escapeString allBytes = refEscape allBytes
                  andalso P.escapeString "" = "" andalso P.escapeString "plain / text" = "plain / text"
                  andalso P.escapeString "\226\130\172" = "\226\130\172"
                  andalso P.escapeString "a\"" = "a\\\"" andalso P.escapeString "\"a" = "\\\"a"
                  andalso P.escapeString "\001" = "\\u0001" andalso P.escapeString "\127" = "\\u007f")
      val () = check ("serializer digest of 300 values: "
                      ^ digest (List.concat
                                  (List.map (fn v => [P.toString v, P.toStringIndent 3 v,
                                                      P.toStringWith short v, P.toStringWith ascii v])
                                            (Check.sampleN 300 Check.defaultSeed Gen.json))))
                     true

      (* cost: linear in the output *)
      fun nest (0, v) = v
        | nest (k, v) = nest (k - 1, JArr [v])
      val deep = nest (20000, JArr [])
      val () = check "a 20,000-deep array prints compact"
                 (P.toString deep = repeat ("[", 20001) ^ repeat ("]", 20001))
      val () = check "a 20,000-deep array prints with indent 0"
                 (P.toStringIndent 0 deep
                  = repeat ("[\n", 20000) ^ "[]" ^ repeat ("\n]", 20000))
      val () = check "a 300-deep array prints indented like the earlier serializer"
                 (P.toStringIndent 2 (nest (300, JInt 1)) = refToStringIndent 2 (nest (300, JInt 1)))
      val kilobyte = CharVector.tabulate (1024, fn i => Char.chr (97 + i mod 26))
      val megabyte = JArr (List.tabulate (1024, fn _ => JStr kilobyte))
      val megaText = P.toString megabyte
      val () = check "a 1 MB array of strings prints and reads back"
                 (String.size megaText = 1024 * 1027 + 1
                  andalso same (parsed lenient megaText, megabyte)
                  andalso P.toStringIndent 1 megabyte = refToStringIndent 1 megabyte)

      (* sortKeys *)
      val messy = JObj [("b", JInt 1), ("a", JObj [("z", JNull), ("y", JArr [JObj [("q", JInt 1), ("p", JInt 2)]])]),
                        ("b", JInt 2), ("", JInt 0), ("B", JInt 3)]
      val () = checkString "toStringWith sortKeys"
                 ("{\"\":0,\"B\":3,\"a\":{\"y\":[{\"p\":2,\"q\":1}],\"z\":null},\"b\":1,\"b\":2}",
                  P.toStringWith sorted messy)
      val () = checkString "toStringWith sortKeys and indent"
                 ("{\n \"a\": {\n  \"c\": [],\n  \"d\": {}\n },\n \"b\": 1\n}",
                  P.toStringWith (opt {indent = SOME 1, sortKeys = true, asciiOnly = false,
                                       escapeSlash = false, nonFinite = P.AsNull, shortReals = false})
                                 (JObj [("b", JInt 1), ("a", JObj [("d", JObj []), ("c", JArr [])])]))

      (* asciiOnly *)
      val () = checkString "toStringWith asciiOnly: 2-, 3- and 4-byte characters"
                 ("\"a\\u00e9\\u20ac\\ud83d\\ude00z\"",
                  P.toStringWith ascii (JStr "a\195\169\226\130\172\240\159\152\128z"))
      val () = checkString "toStringWith asciiOnly: first and last of each length"
                 ("\"\\u0080\\u07ff\\u0800\\uffff\\ud800\\udc00\\udbff\\udfff\"",
                  P.toStringWith ascii
                    (JStr "\194\128\223\191\224\160\128\239\191\191\240\144\128\128\244\143\191\191"))
      val () = checkString "toStringWith asciiOnly: keys too, ASCII untouched"
                 ("{\"\\u00e9\":\"plain \\n \\u007f\"}",
                  P.toStringWith ascii (JObj [("\195\169", JStr "plain \n \127")]))
      val () = checkString "toStringWith asciiOnly: bytes that are not UTF-8 print as U+FFFD"
                 ("\"\\ufffd|\\ufffd\\ufffd|\\ufffd\\ufffd\\ufffd|\\ufffda|\\ufffd\\ufffd\\ufffd\\ufffd\"",
                  P.toStringWith ascii
                    (JStr "\255|\192\128|\237\160\128|\195a|\244\144\128\128"))
      val () = check "prop: asciiOnly output is ASCII and reads back as the same UTF-8"
                 (Gen.holds 300
                    (Check.forAll Gen.utf8Text String.toString
                       (fn s =>
                          let val out = P.toStringWith ascii (JObj [(s, JStr s)])
                          in CharVector.all (fn c => c < #"\127" andalso c >= #" ") out
                             andalso same (parsed strict out, JObj [(s, JStr s)])
                          end)))
      val () = check "prop: asciiOnly output is always ASCII, whatever the bytes"
                 (Gen.holds 300
                    (Check.forAll Gen.json refToString
                       (fn v => CharVector.all (fn c => c < #"\128")
                                               (P.toStringWith ascii v))))

      (* escapeSlash *)
      val () = checkString "toStringWith escapeSlash"
                 ("{\"a\\/b\":\"<\\/script>\\/\\/\"}",
                  P.toStringWith slash (JObj [("a/b", JStr "</script>//")]))
      val () = checkString "without escapeSlash a solidus prints as it is"
                 ("\"a/b\"", P.toStringWith base (JStr "a/b"))
      val () = check "prop: escapeSlash output has no bare solidus and reads back"
                 (Gen.holds 300
                    (Check.forAll Gen.json refToString
                       (fn v =>
                          let
                            val out = P.toStringWith slash v
                            fun bare (i, prev) =
                                i < String.size out andalso
                                ((String.sub (out, i) = #"/" andalso prev <> #"\\")
                                 orelse bare (i + 1, String.sub (out, i)))
                          in
                            not (bare (0, #" ")) andalso same (parsed lenient out, v)
                          end)))

      (* nonFinite *)
      val inf = 1.0 / 0.0
      val nan = 0.0 / 0.0
      val () = checkString "nonFinite = AsNull prints null"
                 ("[null,null,null,1.0]",
                  P.toStringWith base (JArr [JReal inf, JReal (~inf), JReal nan, JReal 1.0]))
      val () = check "nonFinite = Raise raises NonFinite"
                 (List.all (fn x => (ignore (P.toStringWith raising (JArr [JInt 1, JObj [("k", JReal x)]])); false)
                                    handle P.NonFinite => true)
                           [inf, ~inf, nan])
      val () = checkString "nonFinite = Raise leaves finite values alone"
                 ("[1.0,-2.5000000000000000e0,null]",
                  P.toStringWith raising (JArr [JReal 1.0, JReal (~5.0 / 2.0), JNull]))
      val () = check "nonFinite = Raise with shortReals raises too"
                 ((ignore (P.toStringWith
                             (opt {indent = NONE, sortKeys = false, asciiOnly = false,
                                   escapeSlash = false, nonFinite = P.Raise, shortReals = true})
                             (JReal nan)); false)
                  handle P.NonFinite => true)

      (* shortReals *)
      val () = checkString "toStringWith shortReals"
                 ("[0.1,2.5,-3.0,1e+21,1.5e-7,-0.0,null,7]",
                  P.toStringWith short
                    (JArr [JReal (1.0 / 10.0), JReal (5.0 / 2.0), JReal ~3.0, JReal (Gen.pow10 21),
                           JReal (15.0 / Gen.pow10 8), JReal ~0.0, JReal inf, JInt 7]))
      val () = checkString "without shortReals reals keep the 17-digit form"
                 ("[1.0000000000000001e-1,2.5000000000000000e0]",
                  P.toStringWith base (JArr [JReal (1.0 / 10.0), JReal (5.0 / 2.0)]))
      fun bitEqual (a, b) =
          case (a, b) of
              (JReal x, JReal y) => sameReal (x, y)
            | (JArr xs, JArr ys) => ListPair.allEq bitEqual (xs, ys)
            | (JObj xs, JObj ys) =>
                ListPair.allEq (fn ((k1, v1), (k2, v2)) => k1 = k2 andalso bitEqual (v1, v2)) (xs, ys)
            | _ => U.equalOrdered (a, b)
      val () = check "prop: shortReals output reads back bit for bit, with either parser"
                 (Gen.holds 300
                    (Check.forAll Gen.json refToString
                       (fn v =>
                          let val out = P.toStringWith short v
                          in (case parsed lenient out of SOME w => bitEqual (v, w) | NONE => false)
                             andalso (case viaParsec out of SOME w => bitEqual (v, w) | NONE => false)
                          end)))

      (* everything at once *)
      val () = checkString "toStringWith: all options together"
                 ("{\n  \"a\": [\n    0.1,\n    3\n  ],\n  \"b\": \"a\\/b\\u20ac\\ud83d\\ude00\\ufffd\"\n}",
                  P.toStringWith
                    (opt {indent = SOME 2, sortKeys = true, asciiOnly = true, escapeSlash = true,
                          nonFinite = P.Raise, shortReals = true})
                    (JObj [("b", JStr "a/b\226\130\172\240\159\152\128\255"),
                           ("a", JArr [JReal (1.0 / 10.0), JInt 3])]))
      val () = checkString "toStringWith: empty containers and a negative indent"
                 ("[\n[],\n{}\n]",
                  P.toStringWith (indented ~3) (JArr [JArr [], JObj []]))
    in () end

  fun run () =
    (runScannerTests ();
     runMemberTests ();
     runUtilTests ();
     runReaderTests ();
     runRealTests ();
     runSerializerTests ())
end
