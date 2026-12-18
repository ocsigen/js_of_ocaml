# Module `Wasm_of_ocaml_compiler.Typing`

```ocaml
module Integer : sig ... end
```
```ocaml
type boxed_number = 
  | Int32
  | Int64
  | Nativeint
  | Float
  | Float32
```
```ocaml
type boxed_status = 
  | Boxed
  | Unboxed
```
```ocaml
type typ = 
  | Top
  | Int of Integer.kind
  | Number of boxed_number * boxed_status
  | Tuple of typ array
  | Bigarray of Js_of_ocaml_compiler.Optimization_hint.Bigarray.t
  | Null
  | Bot
```
```ocaml
val constant_type : Js_of_ocaml_compiler.Code.constant -> typ
```
```ocaml
val join : typ -> typ -> typ
```
```ocaml
val conversion : 
  from:typ ->
  into:typ ->
  Js_of_ocaml_compiler.Code.wasm_conversion option
```
The wasm conversion needed to coerce a value of type `from` into representation `into`, or `None` if no conversion is needed or possible (`kind_mismatch`). Single source of truth for the box/unbox/tag/untag lattice.

```ocaml
val kind_mismatch : from:typ -> into:typ -> bool
```
Whether a number of another kind is expected (an untagged integer or an unboxed number of another kind), which happens on dead paths only. No conversion applies: the code generator uses a dummy value.

```ocaml
val conversion_type : Js_of_ocaml_compiler.Code.wasm_conversion -> typ
```
The type of the result of a conversion

```ocaml
val bigarray_element_type : 
  Js_of_ocaml_compiler.Optimization_hint.Bigarray.kind ->
  typ
```
```ocaml
type t
```
```ocaml
val var_type : t -> Js_of_ocaml_compiler.Code.Var.t -> typ
```
```ocaml
val prim_result_type : 
  t ->
  string ->
  Js_of_ocaml_compiler.Code.prim_arg list ->
  typ
```
The type of the result of a primitive, given the types of its arguments. It is `Top` for the primitives whose result type depends on the context of the call.

```ocaml
val set_var_type : t -> Js_of_ocaml_compiler.Code.Var.t -> typ -> unit
```
```ocaml
val return_type : t -> Js_of_ocaml_compiler.Code.Var.t -> typ
```
```ocaml
val is_unboxed : typ -> bool
```
Whether values of this type are not represented by references

```ocaml
val reset : unit -> unit
```
```ocaml
type prim_args = 
  | Values (* It takes values *)
  | Typed of typ list (* It takes arguments of these types *)
  | Computed of hint:Js_of_ocaml_compiler.Optimization_hint.ccall option ->
    info:Js_of_ocaml_compiler.Global_flow.info ->
    (Js_of_ocaml_compiler.Code.prim_arg * typ) list ->
    typ list (* It takes arguments of the types computed from its hint and from its arguments and their types *)
  | Any_representation (* It takes unboxed numbers boxed, and its other arguments in any representation, examining their types *)
```
The arguments of a primitive

```ocaml
val register_prim : 
  string ->
  ?args:prim_args ->
  ?kind:Js_of_ocaml_compiler.Primitive.kind ->
  unbox:bool ->
  typ ->
  unit
```
The arguments are `Values` by default. The primitives which may raise an exception have kind ``Mutator` (the default).

```ocaml
val may_raise : Js_of_ocaml_compiler.Code.instr -> bool
```
Whether the execution of an instruction may not proceed to the next one: it is a call, or a primitive which may raise an exception

```ocaml
val prim_sig : string -> prim_args * typ
```
```ocaml
val f : 
  global_flow_state:Js_of_ocaml_compiler.Global_flow.state ->
  global_flow_info:Js_of_ocaml_compiler.Global_flow.info ->
  fun_info:Js_of_ocaml_compiler.Call_graph_analysis.t ->
  deadcode_sentinel:Js_of_ocaml_compiler.Code.Var.t ->
  int_ranges:Int_range.t option ->
  raising_functions:(t -> unit Js_of_ocaml_compiler.Code.Var.Hashtbl.t) ->
  Js_of_ocaml_compiler.Code.program ->
  t * unit Js_of_ocaml_compiler.Code.Var.Hashtbl.t
```
The result of the range analysis, when available, is used to find the arithmetic operations which cannot overflow. Also returns the raising functions, computed by `raising_functions` from the types. Their integer return values are tagged, so that they can return null.
