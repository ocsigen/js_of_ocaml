# Module `Js_of_ocaml_compiler.Call_graph_analysis`

```ocaml
type t
```
```ocaml
val direct_calls_only : t -> Code.Var.t -> bool
```
```ocaml
val known_callee : 
  Global_flow.info ->
  t ->
  wrappable:(Code.Var.t -> bool) ->
  bool ->
  Code.Var.t ->
  Code.Var.t option
```
`known_callee info t ~wrappable exact f` is the function called at a call site `Apply { f; exact; _ }` when it is the only possible callee and the call can be a direct call: the function is only called directly, or it is `wrappable`.

```ocaml
val raising_functions : 
  ?cold:(Code.Var.t -> bool) ->
  ?on_call:
    (Code.Var.t option ->
      Code.Addr.t ->
      Code.Var.t ->
      f:Code.Var.t ->
      Code.Var.t ->
      in_handler:bool ->
      unit) ->
  Code.program ->
  Global_flow.info ->
  t ->
  wrappable:(Code.Var.t -> bool) ->
  tail_calls:bool ->
  (Code.Var.t -> bool) ->
  unit Js_of_ocaml_compiler.Code.Var.Hashtbl.t
```
Functions which signal exceptions by returning a sentinel value (null in Wasm). The functions that are not only called directly (`direct_calls_only` is false) must be wrapped: the function called through closures converts the sentinel value back into an exception. Only functions satisfying `wrappable` are considered for this. When `tail_calls` is true, tail calls are actual tail calls (Wasm), which restricts the functions that can be raising. Exceptions `cold` holds of do not make a function raising. `on_call h pc x ~f g ~in_handler` is called on each call `Let (x, Apply { f; _ })` of block `pc` of function `h` (or of the toplevel code) whose callee `g` is known, and tells whether it occurs in the body of a handler.

```ocaml
val f : Code.program -> Global_flow.info -> t
```
