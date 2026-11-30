# Module `Js_of_ocaml_compiler`

```ocaml
module Annot_lexer : sig ... end
```
```ocaml
module Annot_parser : sig ... end
```
```ocaml
module Base64 : sig ... end
```
Base64 RFC4648 implementation.

```ocaml
module Bool_context : sig ... end
```
```ocaml
module Box_assigned : sig ... end
```
```ocaml
module Build_info : sig ... end
```
```ocaml
module Build_path_prefix_map : sig ... end
```
Rewrite paths for reproducible builds

```ocaml
module Builtins : sig ... end
```
```ocaml
module Call_graph_analysis : sig ... end
```
```ocaml
module Clone_higher_order : sig ... end
```
```ocaml
module Code : sig ... end
```
```ocaml
module Compiler_version : sig ... end
```
```ocaml
module Cond_propagation : sig ... end
```
```ocaml
module Config : sig ... end
```
```ocaml
module Deadcode : sig ... end
```
```ocaml
module Debug : sig ... end
```
```ocaml
module Dgraph : sig ... end
```
```ocaml
module Driver : sig ... end
```
```ocaml
module Duplicate : sig ... end
```
```ocaml
module Effects : sig ... end
```
```ocaml
module Eval : sig ... end
```
```ocaml
module Findlib : sig ... end
```
```ocaml
module Flow : sig ... end
```
```ocaml
module Flow_lexer : sig ... end
```
```ocaml
module Freevars : sig ... end
```
```ocaml
module Fs : sig ... end
```
```ocaml
module Generate : sig ... end
```
```ocaml
module Generate_closure : sig ... end
```
```ocaml
module Global_constant : sig ... end
```
```ocaml
module Global_deadcode : sig ... end
```
Global deadcode elimination pass.

```ocaml
module Global_flow : sig ... end
```
```ocaml
module Global_name : sig ... end
```
```ocaml
module Inline : sig ... end
```
```ocaml
module Instr : sig ... end
```
```ocaml
module Int_set : sig ... end
```
Persistent sets of non-negative integers.

```ocaml
module Int_trie : sig ... end
```
Persistent maps indexed by non-negative integers.

```ocaml
module Javascript : sig ... end
```
```ocaml
module Js_assign : sig ... end
```
```ocaml
module Js_constant_sinking : sig ... end
```
```ocaml
module Js_output : sig ... end
```
```ocaml
module Js_parser : sig ... end
```
```ocaml
module Js_simpl : sig ... end
```
```ocaml
module Js_token : sig ... end
```
```ocaml
module Js_traverse : sig ... end
```
```ocaml
module Js_variable_coalescing : sig ... end
```
Liveness analysis and variable coalescing for JavaScript generation.

```ocaml
module Lambda_lifting : sig ... end
```
```ocaml
module Lambda_lifting_simple : sig ... end
```
```ocaml
module Linear_scan : sig ... end
```
Variable coalescing by linear scan, shared by `Js_variable_coalescing` and the Wasm backend's `Var_coalescing`.

```ocaml
module Link_js : sig ... end
```
```ocaml
module Linker : sig ... end
```
```ocaml
module Loc : sig ... end
```
```ocaml
module Macro : sig ... end
```
```ocaml
module Magic_number : sig ... end
```
```ocaml
module Mlvalue : sig ... end
```
```ocaml
module Ocaml_compiler : sig ... end
```
```ocaml
module Ocaml_version : sig ... end
```
```ocaml
module Optimization_hint : sig ... end
```
```ocaml
module Parse_bytecode : sig ... end
```
```ocaml
module Parse_info : sig ... end
```
```ocaml
module Parse_js : sig ... end
```
```ocaml
module Partial_cps_analysis : sig ... end
```
```ocaml
module Phisimpl : sig ... end
```
```ocaml
module Pqueue : sig ... end
```
```ocaml
module Pretty_print : sig ... end
```
```ocaml
module Primitive : sig ... end
```
```ocaml
module Profile : sig ... end
```
```ocaml
module Pseudo_fs : sig ... end
```
```ocaml
module Pure_fun : sig ... end
```
```ocaml
module Raising_calls : sig ... end
```
Functions which signal exceptions by returning a sentinel value (JavaScript backend).

```ocaml
module Ref_unboxing : sig ... end
```
```ocaml
module Reserved : sig ... end
```
```ocaml
module Shape : sig ... end
```
```ocaml
module Source_map : sig ... end
```
```ocaml
module Specialize : sig ... end
```
```ocaml
module Specialize_js : sig ... end
```
```ocaml
module Stdlib : sig ... end
```
```ocaml
module Strongly_connected_components : sig ... end
```
Kosaraju's algorithm for strongly connected components.

```ocaml
module Structure : sig ... end
```
```ocaml
module Subst : sig ... end
```
```ocaml
module Tailcall : sig ... end
```
```ocaml
module Target_env : sig ... end
```
```ocaml
module Targetint : sig ... end
```
```ocaml
module Timer : sig ... end
```
```ocaml
module Unit_info : sig ... end
```
```ocaml
module Var_printer : sig ... end
```
```ocaml
module Vlq64 : sig ... end
```
```ocaml
module Warning : sig ... end
```
