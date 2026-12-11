(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2026 Jérôme Vouillon
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open Util

(* The registration of a name that is not looked up by the runtime is
   removed when compiling an executable, but not with --toplevel or
   --dynlink: code loaded later may look the name up. The primitive is
   called directly so that the name is a constant at the call site,
   whether or not [Callback.register] gets inlined. *)

let%expect_test "registration of a named value" =
  let prog =
    {|
external register_named_value : string -> Obj.t -> unit = "caml_register_named_value"

let () = register_named_value "Test.named_value" (Obj.repr 42)
|}
  in
  let check flags =
    let p = compile_and_parse_whole_program ~flags prog in
    print_program p;
    let output = [%expect.output] in
    let kept =
      match Str.search_forward (Str.regexp_string "\"Test.named_value\"") output 0 with
      | _ -> true
      | exception Not_found -> false
    in
    Printf.sprintf
      "%s: %s"
      (String.concat " " ("js_of_ocaml" :: flags))
      (if kept then "kept" else "removed")
  in
  let results = List.map check [ []; [ "--dynlink" ]; [ "--toplevel" ] ] in
  List.iter print_endline results;
  [%expect
    {|
    js_of_ocaml: removed
    js_of_ocaml --dynlink: kept
    js_of_ocaml --toplevel: kept
    |}]
