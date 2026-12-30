(* jsonpatch.sig

   RFC 6901 (JSON Pointer) and RFC 6902 (JSON Patch), in pure Standard ML,
   built on the vendored sml-json `Json.json` AST.

   JSON Pointer (RFC 6901): a "/foo/0/bar"-style path syntax addressing into
   a JSON document. `~1` decodes to `/` and `~0` decodes to `~` within a
   path segment (so a literal `/` or `~` inside a key can be addressed).
   The empty string `""` addresses the whole document.

   JSON Patch (RFC 6902): a JSON array of operation objects
   (`{"op":"add","path":"/foo/1","value":42}`, etc.) applied to a document
   in sequence. `apply` is all-or-nothing: if any operation fails --
   including a `test` operation whose value doesn't match -- the whole
   patch is aborted and `NONE` is returned; no partial result is produced.

   Note: the RFC/task's suggested type name `op` is an SML reserved word
   (used for `op +` prefix notation) and cannot be a type/datatype
   identifier, so the patch-operation datatype here is named `patchOp`. *)

signature JSONPATCH =
sig
  (* Look up the value at a JSON Pointer path within a document.
     `pointerGet doc ""` returns the whole document. `NONE` if the pointer
     is malformed (doesn't start with `/` and isn't empty, or has a `~` that
     is not part of `~0` or `~1`) or does not
     address an existing location (missing object key, out-of-range or
     non-numeric array index, indexing into a scalar, etc.). *)
  val pointerGet : Json.json -> string -> Json.json option

  datatype patchOp =
      Add of {path : string, value : Json.json}
    | Remove of {path : string}
    | Replace of {path : string, value : Json.json}
    | Move of {from : string, path : string}
    | Copy of {from : string, path : string}
    | Test of {path : string, value : Json.json}

  (* Parse a JSON Patch document (a JSON array of operation objects) into a
     `patchOp list`. `NONE` if the top level isn't an array, an element
     isn't an object, the `op` field is missing/unrecognized, or a
     required field for that op (`path`, `value`, `from`) is missing or
     not the right JSON type (e.g. `path` must be a JSON string). *)
  val parseOps : Json.json -> patchOp list option

  (* Apply a sequence of patch operations to a document, in order.
     `NONE` if any operation fails: `add`/`remove`/`replace` at a path
     whose parent doesn't exist or isn't the right container kind, an
     out-of-bounds or malformed array index, `move`/`copy` from a
     nonexistent location, `move` where `from` is a proper prefix of
     `path` (moving a value into one of its own children), or a `test`
     operation whose value doesn't deep-equal the document's current value
     at that path (numbers are equal when numerically equal, so `1` matches
     `1.0`). On failure the whole patch is discarded -- there is no
     partially-applied result. *)
  val apply : Json.json -> patchOp list -> Json.json option
end
