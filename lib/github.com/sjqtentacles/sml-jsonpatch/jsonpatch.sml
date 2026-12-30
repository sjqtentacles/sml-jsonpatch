(* jsonpatch.sml - RFC 6901 JSON Pointer + RFC 6902 JSON Patch, built on the
   vendored sml-json `Json.json` AST.

   All navigation/rebuild is purely functional: applying an operation never
   mutates the input document, it builds a new tree sharing whatever
   subtrees weren't on the path to the edited location. *)

structure Jsonpatch :> JSONPATCH =
struct
  open Json

  (* ---------------------------------------------------------------- *)
  (* JSON deep equality. `json` has no derived equality (`JReal` carries a
     `real`). Object member order is treated as insignificant, matching
     RFC 8259 (objects are unordered maps) and the RFC 6902 `test`
     operation's requirement to pass "despite rearrangement". Arrays are
     order-sensitive. Numbers compare by value (RFC 6902 section 4.6), so 1
     equals 1.0. Members that repeat a key are paired in source order. *)
  fun sortMembers kvs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (x :: xs, y :: ys) =
            if String.<= (#1 x, #1 y) then x :: merge (xs, y :: ys)
            else y :: merge (x :: xs, ys)
      fun sort xs =
        if List.length xs < 2 then xs
        else
          let val half = List.length xs div 2
          in merge (sort (List.take (xs, half)), sort (List.drop (xs, half))) end
    in sort kvs end

  fun intEqReal (n, r) =
    Real.isFinite r andalso Real.== (r, Real.realFloor r)
    andalso Real.toLargeInt IEEEReal.TO_NEGINF r = n

  fun jsonEq (a, b) =
    case (a, b) of
        (JNull, JNull) => true
      | (JBool x, JBool y) => x = y
      | (JInt x, JInt y) => x = y
      | (JReal x, JReal y) => Real.== (x, y)
      | (JInt x, JReal y) => intEqReal (x, y)
      | (JReal x, JInt y) => intEqReal (y, x)
      | (JStr x, JStr y) => x = y
      | (JArr xs, JArr ys) =>
          List.length xs = List.length ys andalso ListPair.all jsonEq (xs, ys)
      | (JObj xs, JObj ys) =>
          List.length xs = List.length ys
          andalso ListPair.all
                    (fn ((k, v), (k2, v2)) => k = k2 andalso jsonEq (v, v2))
                    (sortMembers xs, sortMembers ys)
      | _ => false

  (* ---------------------------------------------------------------- *)
  (* JSON Pointer (RFC 6901) *)

  (* Decode one reference-token: "~1" -> "/", "~0" -> "~", single pass,
     left to right (order matters: this must run *after* splitting on raw
     '/' bytes, which the ~1 escape protects from being treated as a path
     separator). *)
  fun unescapeToken tok =
    let
      fun go ([], acc) = SOME (String.implode (List.rev acc))
        | go (#"~" :: #"0" :: rest, acc) = go (rest, #"~" :: acc)
        | go (#"~" :: #"1" :: rest, acc) = go (rest, #"/" :: acc)
        | go (#"~" :: _, _) = NONE
        | go (c :: rest, acc) = go (rest, c :: acc)
    in go (String.explode tok, []) end

  fun unescapeAll [] = SOME []
    | unescapeAll (tok :: toks) =
        case (unescapeToken tok, unescapeAll toks) of
            (SOME t, SOME ts) => SOME (t :: ts)
          | _ => NONE

  (* "" -> SOME [] (whole document). Otherwise must start with '/'; split on
     '/' and unescape each token. NONE for malformed pointer syntax, which
     includes a '~' not followed by '0' or '1'. *)
  fun splitPointer "" = SOME []
    | splitPointer p =
        if String.sub (p, 0) <> #"/" then NONE
        else
          case String.fields (fn c => c = #"/") p of
              "" :: rest => unescapeAll rest
            | _ => NONE

  (* Reference-token -> array index: "0", or a nonzero digit followed by
     digits (no leading zeros), digits only. NONE otherwise (including "-",
     which pointerGet correctly treats as "no such element"), and for ten
     digits or more: past any array here, and possibly past a 32-bit int. *)
  fun parseArrayIndex tok =
    if tok = "" orelse String.size tok > 9 then NONE
    else if tok = "0" then SOME 0
    else if String.sub (tok, 0) = #"0" then NONE
    else if List.all Char.isDigit (String.explode tok) then Int.fromString tok
    else NONE

  fun getAt (doc, []) = SOME doc
    | getAt (doc, tok :: rest) =
        case doc of
            JObj kvs =>
              (case List.find (fn (k, _) => k = tok) kvs of
                   SOME (_, v) => getAt (v, rest)
                 | NONE => NONE)
          | JArr xs =>
              (case parseArrayIndex tok of
                   NONE => NONE
                 | SOME i => if i < 0 orelse i >= List.length xs then NONE
                             else getAt (List.nth (xs, i), rest))
          | _ => NONE

  fun pointerGet doc pointer =
    case splitPointer pointer of
        NONE => NONE
      | SOME tokens => getAt (doc, tokens)

  (* ---------------------------------------------------------------- *)
  (* container rebuilding: walk down to the direct parent of the final
     token, apply `leafFn` to (parent, lastToken) to get the new parent,
     then reconstruct every ancestor with the modified child spliced back
     in. Used by add/remove/replace. *)

  fun mapi f xs =
    let fun go (_, []) = []
          | go (i, y :: ys) = f (i, y) :: go (i + 1, ys)
    in go (0, xs) end

  fun rebuild (doc, [tok], leafFn) = leafFn (doc, tok)
    | rebuild (doc, tok :: rest, leafFn) =
        (case doc of
             JObj kvs =>
               (case List.find (fn (k, _) => k = tok) kvs of
                    NONE => NONE
                  | SOME (_, child) =>
                      (case rebuild (child, rest, leafFn) of
                           NONE => NONE
                         | SOME child' =>
                             SOME (JObj (List.map (fn (k, v) => if k = tok then (k, child') else (k, v)) kvs))))
           | JArr xs =>
               (case parseArrayIndex tok of
                    NONE => NONE
                  | SOME i =>
                      if i < 0 orelse i >= List.length xs then NONE
                      else
                        (case rebuild (List.nth (xs, i), rest, leafFn) of
                             NONE => NONE
                           | SOME child' => SOME (JArr (mapi (fn (j, v) => if j = i then child' else v) xs))))
           | _ => NONE)
    | rebuild (_, [], _) = NONE (* unreachable: callers always pass a nonempty token list *)

  (* --- add: member may or may not already exist; array index may equal
     length (append), or the literal token "-" also means append. --- *)
  fun leafAdd value (parent, tok) =
    case parent of
        JObj kvs =>
          if List.exists (fn (k, _) => k = tok) kvs
          then SOME (JObj (List.map (fn (k, v) => if k = tok then (k, value) else (k, v)) kvs))
          else SOME (JObj (kvs @ [(tok, value)]))
      | JArr xs =>
          let val len = List.length xs
          in
            if tok = "-" then SOME (JArr (xs @ [value]))
            else
              case parseArrayIndex tok of
                  NONE => NONE
                | SOME i =>
                    if i < 0 orelse i > len then NONE
                    else SOME (JArr (List.take (xs, i) @ (value :: List.drop (xs, i))))
          end
      | _ => NONE

  (* --- remove: member/index must already exist. --- *)
  fun leafRemove (parent, tok) =
    case parent of
        JObj kvs =>
          if List.exists (fn (k, _) => k = tok) kvs
          then SOME (JObj (List.filter (fn (k, _) => k <> tok) kvs))
          else NONE
      | JArr xs =>
          let val len = List.length xs
          in
            case parseArrayIndex tok of
                NONE => NONE
              | SOME i => if i < 0 orelse i >= len then NONE
                          else SOME (JArr (List.take (xs, i) @ List.drop (xs, i + 1)))
          end
      | _ => NONE

  (* --- replace: member/index must already exist ("-" is not valid here,
     there is nothing existing at the not-yet-appended slot). --- *)
  fun leafReplace value (parent, tok) =
    case parent of
        JObj kvs =>
          if List.exists (fn (k, _) => k = tok) kvs
          then SOME (JObj (List.map (fn (k, v) => if k = tok then (k, value) else (k, v)) kvs))
          else NONE
      | JArr xs =>
          let val len = List.length xs
          in
            case parseArrayIndex tok of
                NONE => NONE
              | SOME i => if i < 0 orelse i >= len then NONE
                          else SOME (JArr (List.take (xs, i) @ (value :: List.drop (xs, i + 1))))
          end
      | _ => NONE

  fun addAt (doc, [], value) = SOME value
    | addAt (doc, tokens, value) = rebuild (doc, tokens, leafAdd value)

  fun removeAt (doc, []) = NONE (* removing "the whole document" is undefined; unsupported *)
    | removeAt (doc, tokens) = rebuild (doc, tokens, leafRemove)

  fun replaceAt (doc, [], value) = SOME value
    | replaceAt (doc, tokens, value) = rebuild (doc, tokens, leafReplace value)

  (* ---------------------------------------------------------------- *)
  (* patch operations *)

  datatype patchOp =
      Add of {path : string, value : Json.json}
    | Remove of {path : string}
    | Replace of {path : string, value : Json.json}
    | Move of {from : string, path : string}
    | Copy of {from : string, path : string}
    | Test of {path : string, value : Json.json}

  fun parseOps (JArr elems) =
        let
          fun parseOne (JObj fields) =
                let
                  fun lookup k = List.find (fn (kk, _) => kk = k) fields
                  fun getStr k = case lookup k of SOME (_, JStr s) => SOME s | _ => NONE
                  fun getVal k = case lookup k of SOME (_, v) => SOME v | NONE => NONE
                in
                  case getStr "op" of
                      SOME "add" =>
                        (case (getStr "path", getVal "value") of
                             (SOME p, SOME v) => SOME (Add {path = p, value = v})
                           | _ => NONE)
                    | SOME "remove" =>
                        (case getStr "path" of SOME p => SOME (Remove {path = p}) | NONE => NONE)
                    | SOME "replace" =>
                        (case (getStr "path", getVal "value") of
                             (SOME p, SOME v) => SOME (Replace {path = p, value = v})
                           | _ => NONE)
                    | SOME "move" =>
                        (case (getStr "from", getStr "path") of
                             (SOME f, SOME p) => SOME (Move {from = f, path = p})
                           | _ => NONE)
                    | SOME "copy" =>
                        (case (getStr "from", getStr "path") of
                             (SOME f, SOME p) => SOME (Copy {from = f, path = p})
                           | _ => NONE)
                    | SOME "test" =>
                        (case (getStr "path", getVal "value") of
                             (SOME p, SOME v) => SOME (Test {path = p, value = v})
                           | _ => NONE)
                    | _ => NONE
                end
            | parseOne _ = NONE

          fun go ([], acc) = SOME (List.rev acc)
            | go (e :: es, acc) =
                (case parseOne e of
                     NONE => NONE
                   | SOME p => go (es, p :: acc))
        in go (elems, []) end
    | parseOps _ = NONE

  fun isPrefix ([], _) = true
    | isPrefix (x :: xs, y :: ys) = x = y andalso isPrefix (xs, ys)
    | isPrefix (_, []) = false

  fun isProperPrefix (a, b) = isPrefix (a, b) andalso List.length a < List.length b

  fun applyOne doc (Add {path, value}) =
        (case splitPointer path of NONE => NONE | SOME toks => addAt (doc, toks, value))
    | applyOne doc (Remove {path}) =
        (case splitPointer path of NONE => NONE | SOME toks => removeAt (doc, toks))
    | applyOne doc (Replace {path, value}) =
        (case splitPointer path of NONE => NONE | SOME toks => replaceAt (doc, toks, value))
    | applyOne doc (Move {from, path}) =
        (case (splitPointer from, splitPointer path) of
             (SOME [], SOME []) => SOME doc (* onto itself: nothing to do *)
           | (SOME fromToks, SOME pathToks) =>
               if isProperPrefix (fromToks, pathToks) then NONE
               else
                 (case getAt (doc, fromToks) of
                      NONE => NONE
                    | SOME v =>
                        (case removeAt (doc, fromToks) of
                             NONE => NONE
                           | SOME doc' => addAt (doc', pathToks, v)))
           | _ => NONE)
    | applyOne doc (Copy {from, path}) =
        (case (splitPointer from, splitPointer path) of
             (SOME fromToks, SOME pathToks) =>
               (case getAt (doc, fromToks) of
                    NONE => NONE
                  | SOME v => addAt (doc, pathToks, v))
           | _ => NONE)
    | applyOne doc (Test {path, value}) =
        (case splitPointer path of
             NONE => NONE
           | SOME toks =>
               (case getAt (doc, toks) of
                    NONE => NONE
                  | SOME v => if jsonEq (v, value) then SOME doc else NONE))

  fun apply doc ops =
    let
      fun go (doc, []) = SOME doc
        | go (doc, p :: ps) =
            (case applyOne doc p of
                 NONE => NONE
               | SOME doc' => go (doc', ps))
    in go (doc, ops) end
end
