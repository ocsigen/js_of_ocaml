# Module `Js_of_ocaml_compiler.Cond_propagation`

```ocaml
val f : Code.program -> Code.program
```
Propagate the value of the variable tested by a `Cond` or a `Switch` into the branches where it is known.
