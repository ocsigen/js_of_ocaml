# Module `Config.Flag`

```ocaml
val available : unit -> string list
```
```ocaml
val find : string -> bool
```
```ocaml
val set : string -> bool -> unit
```
```ocaml
val deadcode : unit -> bool
```
```ocaml
val globaldeadcode : unit -> bool
```
```ocaml
val optcall : unit -> bool
```
```ocaml
val shortvar : unit -> bool
```
```ocaml
val compact : unit -> bool
```
```ocaml
val inline : unit -> bool
```
```ocaml
val lcm : unit -> bool
```
```ocaml
val clone_higher_order : unit -> bool
```
```ocaml
val int_range : unit -> bool
```
```ocaml
val share_constant : unit -> bool
```
```ocaml
val staticeval : unit -> bool
```
```ocaml
val cond_propagation : unit -> bool
```
```ocaml
val effects : unit -> bool
```
```ocaml
val genprim : unit -> bool
```
```ocaml
val strictmode : unit -> bool
```
```ocaml
val compact_vardecl : unit -> bool
```
```ocaml
val constant_sinking : unit -> bool
```
```ocaml
val var_coalescing : unit -> bool
```
```ocaml
val wasm_var_coalescing : unit -> bool
```
```ocaml
val wasm_local_sink : unit -> bool
```
```ocaml
val wasm_cast_reuse : unit -> bool
```
```ocaml
val debugger : unit -> bool
```
```ocaml
val pretty : unit -> bool
```
```ocaml
val stable_var : unit -> bool
```
```ocaml
val debuginfo : unit -> bool
```
```ocaml
val excwrap : unit -> bool
```
```ocaml
val exn_sentinel : unit -> bool
```
```ocaml
val improved_stacktrace : unit -> bool
```
```ocaml
val inline_callgen : unit -> bool
```
```ocaml
val safe_string : unit -> bool
```
```ocaml
val introspection : unit -> bool
```
Introcaml: attach their descriptor to allocated blocks and embed the block descriptors, so that `Introspect` can print values. Only enabled by default when the compiler supports introspection.

```ocaml
val use_js_string : unit -> bool
```
```ocaml
val check_magic : unit -> bool
```
```ocaml
val header : unit -> bool
```
```ocaml
val auto_link : unit -> bool
```
```ocaml
val es6 : unit -> bool
```
```ocaml
val load_shapes_auto : unit -> bool
```
```ocaml
val toplevel : unit -> bool
```
```ocaml
val wasi : unit -> bool
```
```ocaml
val split_toplevel : unit -> bool
```
```ocaml
val enable : string -> unit
```
```ocaml
val disable : string -> unit
```
