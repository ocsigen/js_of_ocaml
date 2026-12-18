# Module `Wasm_of_ocaml_compiler.Lcm`

```ocaml
val f : 
  Js_of_ocaml_compiler.Code.program ->
  Typing.t ->
  live_vars:int array ->
  in_cps:Js_of_ocaml_compiler.Effects.in_cps ->
  global_flow_info:Js_of_ocaml_compiler.Global_flow.info ->
  Js_of_ocaml_compiler.Code.program
  * Typing.t
  * Js_of_ocaml_compiler.Effects.in_cps
  * Js_of_ocaml_compiler.Global_flow.info
```
Make the number conversions explicit and place them. The pass binds some calls to fresh variables: the set of CPS calls and the global flow information are updated accordingly.
