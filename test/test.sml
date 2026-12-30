(* Tests for sml-jsonpatch: RFC 6901 JSON Pointer (`pointerGet`) and
   RFC 6902 JSON Patch (`parseOps` / `apply`), built on the vendored
   sml-json `Json.json` AST and parser.

   Sources:
   - RFC 6901 JSON Pointer examples (section 5, "Examples") are transcribed
     from https://www.rfc-editor.org/rfc/rfc6901 using the RFC's own
     canonical example document.
   - A representative subset of RFC 6902 JSON Patch vectors is transcribed
     (doc/patch/expected-or-error, by hand from the published test file) from
     the official test suite at
     https://github.com/json-patch/json-patch-tests (tests.json), spanning
     add/remove/replace/move/copy/test plus the `test`-must-abort-the-whole-
     patch failure behavior, out-of-bounds array indices, leading-zero
     array indices, and malformed-pointer/missing-field patch documents. *)

structure Tests =
struct
  open Harness
  open CharParsec
  open Json
  open Jsonpatch

  (* json has no derived equality (JReal carries a `real`); this mirrors
     sml-json's own test helper, but treats JObj member order as
     insignificant (RFC 8259 objects are unordered; RFC 6902 `test`
     explicitly must pass "despite rearrangement"). *)
  fun jsonEq (a, b) =
    case (a, b) of
        (JNull, JNull) => true
      | (JBool x, JBool y) => x = y
      | (JInt x, JInt y) => x = y
      | (JReal x, JReal y) => Real.abs (x - y) < 1E~9
      | (JStr x, JStr y) => x = y
      | (JArr xs, JArr ys) =>
          List.length xs = List.length ys andalso ListPair.all jsonEq (xs, ys)
      | (JObj xs, JObj ys) =>
          List.length xs = List.length ys
          andalso List.all
                    (fn (k, v) =>
                       case List.find (fn (k2, _) => k2 = k) ys of
                           SOME (_, v2) => jsonEq (v, v2)
                         | NONE => false)
                    xs
      | _ => false

  fun parseDoc s =
    case parseJson s of
        Ok v => v
      | Err _ => raise Fail ("test setup: invalid JSON literal: " ^ s)

  fun checkJsonEq name (expected, actual) =
    if jsonEq (expected, actual) then Harness.check name true
    else
      Harness.check
        (name ^ " (expected " ^ JsonPretty.toString expected
         ^ " but got " ^ JsonPretty.toString actual ^ ")")
        false

  (* Run one patch expected to succeed: parse doc/patch/expected from raw
     JSON text (as in the official suite), apply, and compare. *)
  fun caseOk (name, docStr, patchStr, expectedStr) =
    let
      val doc = parseDoc docStr
      val patchJson = parseDoc patchStr
    in
      case parseOps patchJson of
          NONE => Harness.check (name ^ " (parseOps failed)") false
        | SOME ops =>
            (case apply doc ops of
                 NONE => Harness.check (name ^ " (apply failed, expected success)") false
               | SOME result => checkJsonEq name (parseDoc expectedStr, result))
    end

  (* Run one patch expected to fail -- either parseOps rejects the patch
     document outright, or apply fails (out of bounds, missing target,
     failed `test`, etc). Either is an acceptable failure mode. *)
  fun caseErr (name, docStr, patchStr) =
    let
      val doc = parseDoc docStr
      val patchJson = parseDoc patchStr
    in
      case parseOps patchJson of
          NONE => Harness.check name true
        | SOME ops =>
            (case apply doc ops of
                 NONE => Harness.check name true
               | SOME _ => Harness.check (name ^ " (expected failure but apply succeeded)") false)
    end

  fun runAll () =
    let
      val () = section "RFC 6901 JSON Pointer (rfc-editor.org/rfc/rfc6901 sect. 5 examples)"
      val rfcDoc =
        parseDoc
          "{ \"foo\": [\"bar\", \"baz\"], \"\": 0, \"a/b\": 1, \"c%d\": 2, \
          \\"e^f\": 3, \"g|h\": 4, \"i\\\\j\": 5, \"k\\\"l\": 6, \" \": 7, \"m~n\": 8 }"
      fun getIs name (ptr, expectedStr) =
        case pointerGet rfcDoc ptr of
            NONE => Harness.check (name ^ " (pointerGet returned NONE)") false
          | SOME v => checkJsonEq name (parseDoc expectedStr, v)
      val () = getIs "\"\" -> whole document" ("", "{ \"foo\": [\"bar\", \"baz\"], \"\": 0, \
                                                 \\"a/b\": 1, \"c%d\": 2, \"e^f\": 3, \"g|h\": 4, \
                                                 \\"i\\\\j\": 5, \"k\\\"l\": 6, \" \": 7, \"m~n\": 8 }")
      val () = getIs "/foo -> [\"bar\",\"baz\"]" ("/foo", "[\"bar\",\"baz\"]")
      val () = getIs "/foo/0 -> \"bar\"" ("/foo/0", "\"bar\"")
      val () = getIs "/ -> 0 (empty-string key)" ("/", "0")
      val () = getIs "/a~1b -> 1 (~1 decodes to /)" ("/a~1b", "1")
      val () = getIs "/c%d -> 2" ("/c%d", "2")
      val () = getIs "/e^f -> 3" ("/e^f", "3")
      val () = getIs "/g|h -> 4" ("/g|h", "4")
      val () = getIs "/k\\\"l -> 6" ("/k\"l", "6")
      val () = getIs "/  -> 7 (space key)" ("/ ", "7")
      val () = getIs "/m~0n -> 8 (~0 decodes to ~)" ("/m~0n", "8")
      val () = Harness.check "nonexistent key -> NONE" (not (isSome (pointerGet rfcDoc "/nope")))
      val () = Harness.check "array index out of bounds -> NONE"
                 (not (isSome (pointerGet rfcDoc "/foo/9")))
      val () = Harness.check "leading-zero array index -> NONE"
                 (not (isSome (pointerGet rfcDoc "/foo/01")))
      val () = Harness.check "pointer without leading slash -> NONE"
                 (not (isSome (pointerGet rfcDoc "foo")))
      val () = Harness.check "\"-\" index on array via pointerGet -> NONE (no such element)"
                 (not (isSome (pointerGet rfcDoc "/foo/-")))

      (* --------------------------------------------------------------
         RFC 6902 JSON Patch: representative subset transcribed from the
         official suite, github.com/json-patch/json-patch-tests tests.json *)
      val () = section "RFC 6902 JSON Patch (json-patch/json-patch-tests, representative subset)"

      val () = caseOk ("add replaces any existing field",
                        "{\"foo\": null}",
                        "[{\"op\": \"add\", \"path\": \"/foo\", \"value\":1}]",
                        "{\"foo\": 1}")

      val () = caseOk ("toplevel array: add /0 to []",
                        "[]",
                        "[{\"op\": \"add\", \"path\": \"/0\", \"value\": \"foo\"}]",
                        "[\"foo\"]")

      val () = caseOk ("append to root array document via /-",
                        "[]",
                        "[{\"op\": \"add\", \"path\": \"/-\", \"value\": \"hi\"}]",
                        "[\"hi\"]")

      val () = caseOk ("add into composite value (nested path)",
                        "{\"foo\": 1, \"baz\": [{\"qux\": \"hello\"}]}",
                        "[{\"op\": \"add\", \"path\": \"/baz/0/foo\", \"value\": \"world\"}]",
                        "{\"foo\": 1, \"baz\": [{\"qux\": \"hello\", \"foo\": \"world\"}]}")

      val () = caseOk ("0 can be an object element name (doc is an object, not array)",
                        "{\"foo\": 1}",
                        "[{\"op\": \"add\", \"path\": \"/0\", \"value\": \"bar\"}]",
                        "{\"foo\": 1, \"0\": \"bar\"}")

      val () = caseOk ("array insert shifts later elements",
                        "[\"foo\", \"sil\"]",
                        "[{\"op\": \"add\", \"path\": \"/1\", \"value\": \"bar\"}]",
                        "[\"foo\", \"bar\", \"sil\"]")

      val () = caseOk ("push item to array via last index + 1",
                        "[\"foo\", \"sil\"]",
                        "[{\"op\":\"add\", \"path\": \"/2\", \"value\": \"bar\"}]",
                        "[\"foo\", \"sil\", \"bar\"]")

      val () = caseErr ("add: index greater than array length should fail",
                         "[\"foo\", \"sil\"]",
                         "[{\"op\":\"add\", \"path\": \"/3\", \"value\": \"bar\"}]")

      val () = caseErr ("add: out of bounds (upper)",
                         "{\"bar\": [1, 2]}",
                         "[{\"op\": \"add\", \"path\": \"/bar/8\", \"value\": \"5\"}]")

      val () = caseOk ("remove object key",
                        "{\"foo\": 1, \"bar\": [1, 2, 3, 4]}",
                        "[{\"op\": \"remove\", \"path\": \"/bar\"}]",
                        "{\"foo\": 1}")

      val () = caseOk ("remove nested key",
                        "{\"foo\": 1, \"baz\": [{\"qux\": \"hello\"}]}",
                        "[{\"op\": \"remove\", \"path\": \"/baz/0/qux\"}]",
                        "{\"foo\": 1, \"baz\": [{}]}")

      val () = caseOk ("remove on array",
                        "[1, 2, 3, 4]",
                        "[{\"op\": \"remove\", \"path\": \"/0\"}]",
                        "[2, 3, 4]")

      val () = caseOk ("repeated removes re-index sequentially",
                        "[1, 2, 3, 4]",
                        "[{ \"op\": \"remove\", \"path\": \"/1\" }, { \"op\": \"remove\", \"path\": \"/2\" }]",
                        "[1, 3]")

      val () = caseErr ("remove: nonexistent field should fail",
                         "{\"foo\" : \"bar\"}",
                         "[{\"op\": \"remove\", \"path\": \"/baz\"}]")

      val () = caseErr ("remove: nonexistent index should fail",
                         "[\"foo\", \"bar\"]",
                         "[{\"op\": \"remove\", \"path\": \"/2\"}]")

      val () = caseOk ("replace with composite value",
                        "{\"foo\": 1, \"baz\": [{\"qux\": \"hello\"}]}",
                        "[{\"op\": \"replace\", \"path\": \"/foo\", \"value\": [1, 2, 3, 4]}]",
                        "{\"foo\": [1, 2, 3, 4], \"baz\": [{\"qux\": \"hello\"}]}")

      val () = caseOk ("replace whole document via path \"\"",
                        "{\"foo\": \"bar\"}",
                        "[{\"op\": \"replace\", \"path\": \"\", \"value\": {\"baz\": \"qux\"}}]",
                        "{\"baz\": \"qux\"}")

      val () = caseErr ("replace: missing parent key should fail",
                         "{\"bar\": \"baz\"}",
                         "[{\"op\": \"replace\", \"path\": \"/foo/bar\", \"value\": false}]")

      val () = caseOk ("test should pass despite object member rearrangement",
                        "{\"foo\": {\"foo\": 1, \"bar\": 2}}",
                        "[{\"op\": \"test\", \"path\": \"/foo\", \"value\": {\"bar\": 2, \"foo\": 1}}]",
                        "{\"foo\": {\"foo\": 1, \"bar\": 2}}")

      val () = caseErr ("test op should fail (value mismatch aborts the whole patch)",
                         "{\"foo\": {\"bar\": [1, 2, 5, 4]}}",
                         "[{\"op\": \"test\", \"path\": \"/foo\", \"value\": [1, 2]}]")

      val () =
        (* the critical edge case: a failing `test` mid-sequence must discard
           ALL effects of the patch, including the earlier successful `add` *)
        caseErr ("failing test aborts the whole patch, not just the remaining ops",
                 "{\"foo\": 1}",
                 "[{\"op\": \"add\", \"path\": \"/bar\", \"value\": 2}, \
                 \{\"op\": \"test\", \"path\": \"/foo\", \"value\": 999}]")

      val () =
        (let
           val doc = parseDoc "{\"foo\": 1}"
           val patchJson =
             parseDoc "[{\"op\": \"add\", \"path\": \"/bar\", \"value\": 2}, \
                       \{\"op\": \"test\", \"path\": \"/foo\", \"value\": 999}]"
         in
           case parseOps patchJson of
               NONE => Harness.check "aborted patch: apply is NONE, not partial" false
             | SOME ops =>
                 Harness.check "aborted patch: apply is NONE, not partial"
                   (not (isSome (apply doc ops)))
         end)

      val () = caseOk ("move to same location has no effect",
                        "{\"foo\": 1}",
                        "[{\"op\": \"move\", \"from\": \"/foo\", \"path\": \"/foo\"}]",
                        "{\"foo\": 1}")

      val () = caseOk ("move: rename a key",
                        "{\"foo\": 1, \"baz\": [{\"qux\": \"hello\"}]}",
                        "[{\"op\": \"move\", \"from\": \"/foo\", \"path\": \"/bar\"}]",
                        "{\"baz\": [{\"qux\": \"hello\"}], \"bar\": 1}")

      val () = caseOk ("move: array element to another array (re-index after removal)",
                        "{\"baz\": [{\"qux\": \"hello\"}], \"bar\": 1}",
                        "[{\"op\": \"move\", \"from\": \"/baz/0/qux\", \"path\": \"/baz/1\"}]",
                        "{\"baz\": [{}, \"hello\"], \"bar\": 1}")

      val () = caseErr ("move: from is a proper prefix of path should fail (cyclic move)",
                         "{\"foo\": {\"bar\": 1}}",
                         "[{\"op\": \"move\", \"from\": \"/foo\", \"path\": \"/foo/bar\"}]")

      val () = caseOk ("copy leaves source intact",
                        "{\"baz\": [{\"qux\": \"hello\"}], \"bar\": 1}",
                        "[{\"op\": \"copy\", \"from\": \"/baz/0\", \"path\": \"/boo\"}]",
                        "{\"baz\":[{\"qux\":\"hello\"}],\"bar\":1,\"boo\":{\"qux\":\"hello\"}}")

      val () = caseOk ("copy then replace destination leaves source untouched",
                        "{\"foo\": {\"bar\": {\"baz\": [{\"boo\": \"net\"}]}}}",
                        "[{\"op\": \"copy\", \"from\": \"/foo\", \"path\": \"/bak\"}, \
                        \{\"op\": \"replace\", \"path\": \"/bak/bar/baz/0/boo\", \"value\": \"qux\"}]",
                        "{\"foo\": {\"bar\": {\"baz\": [{\"boo\": \"net\"}]}}, \
                        \\"bak\": {\"bar\": {\"baz\": [{\"boo\":\"qux\"}]}}}")

      val () = caseOk ("adding to /- at nested depth appends at that level",
                        "[1, 2, [3, [4, 5]]]",
                        "[{\"op\": \"add\", \"path\": \"/2/1/-\", \"value\": {\"foo\": [\"bar\", \"baz\"]}}]",
                        "[1, 2, [3, [4, 5, {\"foo\": [\"bar\", \"baz\"]}]]]")

      val () = caseErr ("remove with non-numeric array index token should fail",
                         "{\"foo\": 1, \"baz\": [{\"qux\": \"hello\"}]}",
                         "[{\"op\": \"remove\", \"path\": \"/baz/1e0/qux\"}]")

      val () = caseErr ("test path with leading-zero array index should fail",
                         "[\"foo\", \"bar\"]",
                         "[{\"op\": \"test\", \"path\": \"/01\", \"value\": \"bar\"}]")

      val () = caseErr ("invalid JSON Pointer token (no leading slash) should fail",
                         "{}",
                         "[{\"op\": \"add\", \"path\": \"foo\", \"value\": \"bar\"}]")

      val () = caseErr ("unrecognized op should fail",
                         "{\"foo\": 1}",
                         "[{\"op\": \"spam\", \"path\": \"/foo\", \"value\": 1}]")

      val () = caseErr ("missing 'value' parameter to add should fail",
                         "[1]",
                         "[{\"op\": \"add\", \"path\": \"/-\"}]")

      val () = caseErr ("missing 'from' parameter to move should fail",
                         "{\"foo\": 1}",
                         "[{\"op\": \"move\", \"path\": \"\"}]")

      val () = caseOk ("case sensitivity: /FOO is a different key than /foo",
                        "{\"foo\":\"bar\"}",
                        "[{\"op\": \"add\", \"path\": \"/FOO\", \"value\": \"BAR\"}]",
                        "{\"foo\": \"bar\", \"FOO\": \"BAR\"}")

      val () = section "array index too large for an int"
      val () = Harness.check "11-digit index -> NONE"
                 (not (isSome (pointerGet (JArr [JInt 1]) "/99999999999")))
      val () = Harness.check "20-digit index -> NONE"
                 (not (isSome (pointerGet (JArr [JInt 1]) "/99999999999999999999")))
      val () = caseErr ("add at an 11-digit index should fail",
                         "[1]",
                         "[{\"op\": \"add\", \"path\": \"/99999999999\", \"value\": 1}]")
      val () = caseErr ("remove below a 20-digit index should fail",
                         "[1]",
                         "[{\"op\": \"remove\", \"path\": \"/99999999999999999999/a\"}]")
      val () = caseOk ("a long digit string is still an object key",
                        "{\"99999999999\": 1}",
                        "[{\"op\": \"remove\", \"path\": \"/99999999999\"}]",
                        "{}")

      val () = section "test compares numbers by value (RFC 6902 section 4.6)"
      val () = caseOk ("1 equals 1.0",
                        "{\"a\": 1}",
                        "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 1.0}]",
                        "{\"a\": 1}")
      val () = caseOk ("1.0 equals 1",
                        "{\"a\": 1.0}",
                        "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 1}]",
                        "{\"a\": 1.0}")
      val () = caseOk ("-20 equals -2e1",
                        "{\"a\": -20}",
                        "[{\"op\": \"test\", \"path\": \"/a\", \"value\": -2e1}]",
                        "{\"a\": -20}")
      val () = caseOk ("0 equals -0.0",
                        "{\"a\": 0}",
                        "[{\"op\": \"test\", \"path\": \"/a\", \"value\": -0.0}]",
                        "{\"a\": 0}")
      val () = caseOk ("2^53 equals 9007199254740992.0",
                        "{\"a\": 9007199254740992}",
                        "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 9007199254740992.0}]",
                        "{\"a\": 9007199254740992}")
      val () = caseOk ("0.1 equals 1e-1",
                        "{\"a\": 0.1}",
                        "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 1e-1}]",
                        "{\"a\": 0.1}")
      val () = caseErr ("1e-12 differs from 0.0",
                         "{\"a\": 1e-12}",
                         "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 0.0}]")
      val () = caseErr ("1 differs from 1.5",
                         "{\"a\": 1}",
                         "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 1.5}]")
      val () = caseErr ("-1 differs from -1.5",
                         "{\"a\": -1}",
                         "[{\"op\": \"test\", \"path\": \"/a\", \"value\": -1.5}]")
      val () = caseErr ("2^53 + 1 differs from 9007199254740992.0",
                         "{\"a\": 9007199254740993}",
                         "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 9007199254740992.0}]")
      val () = caseErr ("1 differs from 1e300",
                         "{\"a\": 1}",
                         "[{\"op\": \"test\", \"path\": \"/a\", \"value\": 1e300}]")

      val () = section "stray ~ in a pointer (RFC 6901 section 3)"
      val () = Harness.check "~2 -> NONE"
                 (not (isSome (pointerGet (JObj [("a~2b", JInt 1)]) "/a~2b")))
      val () = Harness.check "trailing ~ -> NONE"
                 (not (isSome (pointerGet (JObj [("a~", JInt 1)]) "/a~")))
      val () = Harness.check "~01 decodes to ~1, not /"
                 (isSome (pointerGet (JObj [("~1", JInt 1)]) "/~01"))
      val () = caseErr ("add at a path ending in ~ should fail",
                         "{}",
                         "[{\"op\": \"add\", \"path\": \"/x~\", \"value\": 1}]")

      val () = section "test on objects with a repeated key"
      val () = caseErr ("document repeats, value does not",
                         "{\"a\": 1, \"a\": 1}",
                         "[{\"op\": \"test\", \"path\": \"\", \"value\": {\"a\": 1, \"b\": 2}}]")
      val () = caseErr ("value repeats, document does not",
                         "{\"a\": 1, \"b\": 2}",
                         "[{\"op\": \"test\", \"path\": \"\", \"value\": {\"a\": 1, \"a\": 1}}]")
      val () = caseErr ("repeated key with different second value",
                         "{\"a\": 1, \"a\": 2}",
                         "[{\"op\": \"test\", \"path\": \"\", \"value\": {\"a\": 1, \"a\": 3}}]")
      val () =
        let val doc = JObj [("a", JInt 1), ("b", JInt 3), ("a", JInt 2)]
        in Harness.check "an object with a repeated key equals itself"
             (isSome (apply doc [Test {path = "", value = doc}]))
        end

      val () = section "move of the whole document onto itself"
      val () = caseOk ("move \"\" to \"\" has no effect",
                        "{\"foo\": 1}",
                        "[{\"op\": \"move\", \"from\": \"\", \"path\": \"\"}]",
                        "{\"foo\": 1}")
      val () = caseErr ("move \"\" into a child should fail",
                         "{\"foo\": 1}",
                         "[{\"op\": \"move\", \"from\": \"\", \"path\": \"/foo\"}]")
    in
      Harness.run ()
    end

  val run = runAll
end
