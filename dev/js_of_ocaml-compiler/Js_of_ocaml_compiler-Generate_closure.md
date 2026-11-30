# Module `Js_of_ocaml_compiler.Generate_closure`

```ocaml
val f : 
  trampolined_calls:Code.Var.Set.t ->
  ?on_split:(Code.Var.t -> Code.Var.t -> unit) ->
  Code.program ->
  Code.program
```
Implement tail calls between mutually recursive functions with trampolines. `trampolined_calls` are the calls which return a trampoline when the stack is too deep (see [`Effects.f`](./Js_of_ocaml_compiler-Effects.md#val-f)). When a closure `f` is split into a trampoline wrapper `f` and an inner function `new_f`, `on_split f new_f` is called.
