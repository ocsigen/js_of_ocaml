# Module `Js_of_ocaml_compiler.Timer`

```ocaml
type t
```
```ocaml
val make : ?get_time:(unit -> float) -> ?enabled:bool -> unit -> t
```
`make ()` starts a timer. The clock is only read when the timer is `enabled`, which should be the case exactly when its value is going to be printed: by default, with `--debug times`. A timer which is not enabled reads `0.`.

```ocaml
val get : t -> float
```
```ocaml
val print : Stdlib.Format.formatter -> t -> unit
```
