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

(* With --enable with-js-error, the JavaScript error attached to an OCaml
   exception is the cause of the Error thrown when the exception escapes
   to JavaScript *)

open Js_of_ocaml

exception Custom of string

let describe : (unit -> unit) Js.callback -> Js.js_string Js.t =
 fun f ->
  Js.Unsafe.fun_call
    (Js.Unsafe.js_expr
       {|(function (f) {
           try { f(); return "no exception"; }
           catch (e) {
             return [e.name, e.message, e.cause instanceof Error].join(" | ");
           } })|})
    [| Js.Unsafe.inject f |]

let () =
  print_endline
    (Js.to_string (describe (Js.wrap_callback (fun () -> raise (Custom "with cause")))))
