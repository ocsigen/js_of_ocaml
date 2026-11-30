# Module `Js_of_ocaml_compiler.Raising_calls`

Functions which signal exceptions by returning a sentinel value (JavaScript backend).

Throwing a JavaScript exception is expensive. A raising function stores the exception in a global and returns the sentinel value `caml_exn_sentinel` instead; its callers test the result.

```ocaml
type t = {
  raising_funcs : Code.Var.Set.t; (* Functions returning the sentinel value on exception *)
  raising_calls : Code.Var.Set.t; (* Variables bound to the result of a call to a raising function *)
  cold_raises : Code.Var.Set.t; (* Exceptions which are seldom caught, and are thus thrown *)
}
```
```ocaml
val empty : t
```
```ocaml
val enabled : unit -> bool
```
Whether functions called under a handler signal exceptions by returning a sentinel value: JavaScript, with optimized calls. (Raising an exception in the body of a handler jumps to the handler whenever `exn-sentinel` is enabled, see `Generate`.)

```ocaml
val cold_exceptions : 
  ?info:Global_flow.info ->
  Code.program ->
  Code.Var.t ->
  bool
```
Whether a raised exception is one which is seldom caught (`Match_failure`, `Assert_failure`, `Undefined_recursive_module`, `Invalid_argument`). Raising it does not make a function raising: it is thrown.

```ocaml
val f : 
  in_cps:Effects.in_cps ->
  trampolined_calls:Effects.trampolined_calls ->
  Code.program ->
  Global_flow.info ->
  Code.program * t
```
A raising function which can be called through closures is split into a body, under a fresh name, and a wrapper with the original name, which calls the body and throws the exception. Direct calls using the original name of the function are redirected to the body.
