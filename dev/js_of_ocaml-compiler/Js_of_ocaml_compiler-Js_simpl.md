# Module `Js_of_ocaml_compiler.Js_simpl`

```ocaml
val enot : Javascript.expression -> Javascript.expression
```
Negation of a condition (the result is only meaningful as a condition).

```ocaml
val if_statement : 
  function_end:(unit -> Javascript.location) ->
  Javascript.expression ->
  Javascript.location ->
  (Javascript.statement * Javascript.location) ->
  bool ->
  (Javascript.statement * Javascript.location) ->
  bool ->
  (Javascript.statement * Javascript.location) list
```
```ocaml
val block : 
  (Javascript.statement * Javascript.location) list ->
  Javascript.statement * Javascript.location
```
```ocaml
val unblock : 
  (Javascript.statement * Javascript.location) ->
  (Javascript.statement * Javascript.location) list
```
```ocaml
val function_body : 
  (Javascript.statement * Javascript.location) list ->
  (Javascript.statement * Javascript.location) list
```
```ocaml
val loop : 
  label:Javascript.Label.t option ->
  has_break:bool ->
  (Javascript.statement * Javascript.location) list ->
  Javascript.location ->
  (Javascript.statement * Javascript.location)
  * (Javascript.statement * Javascript.location) list
```
`loop ~label ~has_break body loc` is an infinite loop of body `body`. When the body starts with an exit test, it becomes the condition of the loop: `for(;;){if(c) break; ...}` is turned into `while(!c){...}` and, when the loop has no other exit, `for(;;){if(c) return e; ...}` is turned into `while(!c){...} return e;`, and `for(;;){if(c){...; continue;} return e;}` into `while(c){...} return e;`. `label` is the label of the loop, if any. `has_break` should be `true` if some `break` in `body` may target the loop. Returns the loop (without its label) and the statements that should follow it.
