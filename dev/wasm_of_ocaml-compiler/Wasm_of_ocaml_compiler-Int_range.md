# Module `Wasm_of_ocaml_compiler.Int_range`

Integer range analysis

```ocaml
type t
```
```ocaml
val f : 
  global_flow_state:Js_of_ocaml_compiler.Global_flow.state ->
  global_flow_info:Js_of_ocaml_compiler.Global_flow.info ->
  Js_of_ocaml_compiler.Code.program ->
  t
```
Compute a range for each integer variable of the program

```ocaml
val cannot_overflow : t -> Js_of_ocaml_compiler.Code.Var.t -> bool
```
Whether the value of this variable is computed without overflow. For a logical shift right, whether the result is a valid integer, which is not the case when a negative integer is shifted by 0\.

```ocaml
val valid_index : 
  t ->
  at:Js_of_ocaml_compiler.Code.Var.t ->
  obj:Js_of_ocaml_compiler.Code.Var.t ->
  Js_of_ocaml_compiler.Code.prim_arg ->
  bool
```
`valid_index st ~at ~obj i` tells whether `i` is a valid index of the array, string or C-layout bigarray `obj` where `at` is defined

```ocaml
type access = 
  | Array_access (* Returns the array *)
  | String_access of string (* The corresponding unchecked primitive *)
  | Bigarray_access (* A bigarray with one dimension; the hint of the primitive tells whether the access is checked *)
```
The primitives which check an index, their first two arguments being the accessed object and the index

```ocaml
val access : string -> access option
```
```ocaml
val may_overflow_prim : string -> bool
```
The arithmetic primitives which may overflow: [`cannot_overflow`](./#val-cannot_overflow) only holds for their result when they do not
