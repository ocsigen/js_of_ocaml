(* Js_of_ocaml
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *)

(* An exception escaping from a callback called by the event loop *)

open Js_of_ocaml

exception Custom of string

let () =
  at_exit (fun () -> print_endline "at_exit");
  let f = Js.wrap_callback (fun () -> raise (Custom "late")) in
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr "setTimeout")
       [| Js.Unsafe.inject f; Js.Unsafe.inject 0 |]
      : Js.Unsafe.any)
