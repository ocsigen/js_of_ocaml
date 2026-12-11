(* A name registered with a constant string and looked up only by a stub
   (named_value.js, named_value.wat): the registration must not be
   removed, neither in separate compilation, where the stubs are not
   known when the unit is compiled, nor in Wasm, where the stubs are not
   scanned for lookups. *)

external register_named_value : string -> Obj.t -> unit = "caml_register_named_value"

external lookup : unit -> bool = "caml_test_named_value_lookup"

let () = register_named_value "Test.named_value" (Obj.repr 42)

let () = print_endline (if lookup () then "found" else "missing")
