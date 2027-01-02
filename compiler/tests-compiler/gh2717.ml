(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2027 Hugo Heuzard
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
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(* https://github.com/ocsigen/js_of_ocaml/issues/2717

   Inlining a tail-recursive function in an exception handler makes the
   exception an argument of the first block of the handler (the loop), while it
   is still used afterwards. *)

let%expect_test _ =
  let prog =
    {|
exception Wrap of exn

let rec is_overflow = function
  | Stack_overflow -> true
  | Wrap e -> is_overflow e
  | _ -> false

let run f = try f () with e -> if is_overflow e then "overflow" else raise e

let () = print_endline (run (fun () -> raise (Wrap Stack_overflow)))

let () =
  match run (fun () -> raise (Wrap Not_found)) with
  | s -> print_endline s
  | exception Wrap Not_found -> print_endline "reraised"
|}
  in
  (* The compiler currently fails. Only keep the error, the rest of the output
     contains absolute paths. *)
  (try Util.compile_and_run prog with Failure _ -> ());
  [%expect.output]
  |> String.split_on_char '\n'
  |> List.filter (fun l -> String.starts_with ~prefix:"Error:" l)
  |> List.iter print_endline;
  [%expect
    {| Error: File "compiler/lib/generate.ml", line 3002, characters 20-26: Assertion failed |}]
