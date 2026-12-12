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

(* A program compiled to an ES module (--esm), started by run.mjs or
   run_no_node.mjs *)

open Js_of_ocaml

let () = print_endline "hello"

let () = Js.export "answer" 42

(* Make the initialization fail, if requested by run_no_node.mjs *)
let () =
  let mode : Js.js_string Js.t Js.Optdef.t = Js.Unsafe.get Js.Unsafe.global "failInit" in
  match Option.map Js.to_string (Js.Optdef.to_option mode) with
  | Some "exit" -> exit 3
  | Some "raise" -> failwith "init"
  | _ -> ()
