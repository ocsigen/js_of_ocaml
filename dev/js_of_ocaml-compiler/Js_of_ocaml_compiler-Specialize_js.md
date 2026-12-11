# Module `Js_of_ocaml_compiler.Specialize_js`

```ocaml
val f : 
  named_value_lookups_known:bool ->
  Flow.Info.t ->
  Code.program ->
  Code.program
```
When `named_value_lookups_known` is true, all the names looked up with `caml_named_value` are known (see [`Primitive.need_named_value`](./Js_of_ocaml_compiler-Primitive.md#val-need_named_value)), and registrations of other names with `caml_register_named_value` are removed.

```ocaml
val f_once_before : Code.program -> Code.program
```
```ocaml
val f_once_after : Code.program -> Code.program
```
