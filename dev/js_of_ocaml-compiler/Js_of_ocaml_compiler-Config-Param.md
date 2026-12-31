# Module `Config.Param`

This module contains parameters that may be modified through command-line flags.

```ocaml
val set : string -> string -> unit
```
```ocaml
val all : 
  unit ->
  (string * string * (string -> (unit, string) Stdlib.Result.t)) list
```
```ocaml
val switch_max_case : unit -> int
```
```ocaml
val inlining_limit : unit -> int
```
```ocaml
val functor_inlining_limit : unit -> int
```
```ocaml
val tailcall_max_depth : unit -> int
```
```ocaml
val constant_list_max_length : unit -> int
```
```ocaml
val expression_max_depth : unit -> int
```
```ocaml
val labelled_block_max_depth : unit -> int
```
```ocaml
val break_sinking_max_depth : unit -> int
```
```ocaml
val toplevel_split_size : unit -> int
```
```ocaml
type tc = 
  | TcNone
  | TcTrampoline
```
```ocaml
val tailcall_optim : unit -> tc
```
```ocaml
val clone_higher_order_budget : unit -> int
```
```ocaml
val lambda_lifting_threshold : unit -> int
```
```ocaml
val lambda_lifting_baseline : unit -> int
```
