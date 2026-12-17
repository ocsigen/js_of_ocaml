# Module `Wasm_of_ocaml_compiler.Bound_checks`

```ocaml
val f : 
  types:Typing.t ->
  ranges:Int_range.t ->
  Js_of_ocaml_compiler.Code.program ->
  Js_of_ocaml_compiler.Code.program
```
Remove the bound checks of array, string and bigarray accesses whose index the range analysis proves to be valid
