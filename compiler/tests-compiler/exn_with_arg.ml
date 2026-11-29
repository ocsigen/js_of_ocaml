(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2026 Hugo Heuzard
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
 * along with this program; if not, should be able to obtain it from
 * https://www.gnu.org/licenses/.
 *)

(* In OxCaml, raise is always reraise, which changes the generated code. *)
[@@@if not oxcaml]

(* [raise] is compiled to a call to a runtime function that performs the
   throw, and attaches the backtrace. For [raise (E arg)], the runtime
   function also builds the exception. A function which only raises, such
   as [fail], keeps a [throw] statement. *)

let prog =
  {|
exception E of int
let f x = if x < 0 then raise (E x) else x
let g s = if s = "" then invalid_arg "g" else s
let h x = match x with 0 -> raise Not_found | 1 -> failwith "one" | _ -> raise (E (x + 1))
let reraise f = try f () with e -> prerr_endline "exn"; raise e
let notrace x = if x < 0 then raise_notrace Exit else x
let fail x = raise (E x)
|}

let%expect_test "generated code" =
  let program = Util.compile_and_parse prog in
  Util.print_fun_decl program (Some "f");
  Util.print_fun_decl program (Some "h");
  Util.print_fun_decl program (Some "reraise");
  Util.print_fun_decl program (Some "notrace");
  Util.print_fun_decl program (Some "fail");
  [%expect
    {|
    function f(x){if(0 <= x) return x; caml_raise_exn_with_arg(E, x);}
    //end
    function h(x){
     if(0 === x) caml_raise_exn(Stdlib[8]);
     if(1 === x) return caml_call1(Stdlib[2], cst_one);
     caml_raise_exn_with_arg(E, x + 1 | 0);
    }
    //end
    function reraise(f){
     try{return caml_call1(f, 0);}
     catch(e$0){
      var e = caml_wrap_exception(e$0);
      caml_call1(Stdlib[53], cst_exn);
      caml_reraise_exn(e);
     }
    }
    //end
    function notrace(x){if(0 <= x) return x; caml_raise_exn_notrace(Stdlib[3]);}
    //end
    function fail(x){throw caml_maybe_attach_backtrace([0, E, x], 1);}
    //end
    |}]

let%expect_test "semantics" =
  Util.compile_and_run
    (prog
    ^ {|
let show f =
  match f () with
  | _ -> print_endline "no exception"
  | exception E n -> Printf.printf "E %d\n" n
  | exception Invalid_argument s -> Printf.printf "Invalid_argument %s\n" s
  | exception Failure s -> Printf.printf "Failure %s\n" s
  | exception Not_found -> print_endline "Not_found"
  | exception Exit -> print_endline "Exit"
let () =
  show (fun () -> f (-3));
  show (fun () -> f 3);
  show (fun () -> g "");
  show (fun () -> h 0);
  show (fun () -> h 1);
  show (fun () -> h 5);
  show (fun () -> reraise (fun () -> h 0));
  show (fun () -> notrace (-1));
  show (fun () -> notrace 1);
  show (fun () -> fail 9);
  (try raise (E 7) with E n as e -> Printf.printf "%d %s\n" n (Printexc.to_string e))
|}
    );
  [%expect
    {|
    exn

    E -3
    no exception
    Invalid_argument g
    Not_found
    Failure one
    E 6
    Not_found
    Exit
    no exception
    E 9
    7 Test.E(7)
    |}]
