(* demo.sml - apply a small fixed RFC 6902 JSON Patch sequence to a fixed
   document and print before/after. Deterministic: identical output on
   every run and both compilers. *)

structure P = Jsonpatch

fun parseOrFail s =
  case Json.parseJson s of
      CharParsec.Ok v => v
    | CharParsec.Err _ => raise Fail "demo: invalid JSON literal"

val doc =
  parseOrFail
    "{\"name\": \"Widget\", \"priceCents\": 999, \"tags\": [\"new\"], \"stock\": {\"warehouse\": 12}}"

val patchJson =
  parseOrFail
    "[ {\"op\": \"replace\", \"path\": \"/priceCents\", \"value\": 1250}, \
    \  {\"op\": \"add\", \"path\": \"/tags/-\", \"value\": \"sale\"}, \
    \  {\"op\": \"remove\", \"path\": \"/stock/warehouse\"}, \
    \  {\"op\": \"add\", \"path\": \"/stock/online\", \"value\": 40}, \
    \  {\"op\": \"copy\", \"from\": \"/name\", \"path\": \"/label\"}, \
    \  {\"op\": \"test\", \"path\": \"/tags/0\", \"value\": \"new\"} ]"

val () = print "Before:\n"
val () = print ("  " ^ JsonPretty.toString doc ^ "\n")

val () = print "\nPatch:\n"
val () = print ("  " ^ JsonPretty.toString patchJson ^ "\n")

val () = print "\nAfter:\n"
val () =
  case P.parseOps patchJson of
      NONE => print "  parseOps failed\n"
    | SOME ops =>
        (case P.apply doc ops of
             NONE => print "  apply failed\n"
           | SOME result => print ("  " ^ JsonPretty.toStringIndent 2 result ^ "\n"))

val () = print "\nPointer lookups against the result:\n"
val () =
  case P.parseOps patchJson of
      NONE => ()
    | SOME ops =>
        (case P.apply doc ops of
             NONE => ()
           | SOME result =>
               let
                 fun show ptr =
                   print ("  " ^ ptr ^ " = "
                          ^ (case P.pointerGet result ptr of
                                 NONE => "<missing>"
                               | SOME v => JsonPretty.toString v)
                          ^ "\n")
               in
                 show "/priceCents";
                 show "/tags";
                 show "/stock";
                 show "/label"
               end)

val () = print "\nA failing `test` aborts the whole patch:\n"
val badPatchJson =
  parseOrFail
    "[ {\"op\": \"add\", \"path\": \"/tags/-\", \"value\": \"should-not-stick\"}, \
    \  {\"op\": \"test\", \"path\": \"/priceCents\", \"value\": 0} ]"
val () =
  case P.parseOps badPatchJson of
      NONE => print "  parseOps failed\n"
    | SOME ops =>
        (case P.apply doc ops of
             NONE => print "  apply -> NONE (whole patch discarded, doc unchanged)\n"
           | SOME _ => print "  unexpectedly succeeded\n")
