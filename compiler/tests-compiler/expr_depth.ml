(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2020 Hugo Heuzard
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

(* Expressions which are used once are inlined into one another. Without
   a bound, a long chain of them becomes one deeply nested JavaScript
   expression, and the JavaScript parser overflows its stack when the
   program is loaded. *)

let n = 3000

let chain ~init f =
  let b = ref init in
  for i = 0 to n - 1 do
    b := f i !b
  done;
  !b

let prog =
  Printf.sprintf
    {|
let n = Array.length Sys.argv - 1
let s = Sys.argv.(0)

type t = Leaf | Node of int * t

let rec size = function Leaf -> 0 | Node (_, t) -> 1 + size t

(* A list whose elements are not constant *)
let l = [ %s ]

(* Nested blocks which are not lists *)
let t = %s

(* Nested function calls *)
let c = %s

(* Nested arithmetic operations *)
let a = %s

let () =
  Printf.printf "%%d %%d %%d %%d\n"
    (List.fold_left (+) 0 l)
    (size t)
    (String.length c - String.length s)
    (a land 0xffff)
|}
    (String.concat "; " (List.init n (fun i -> Printf.sprintf "n + %d" i)))
    (chain ~init:"Leaf" (fun i t -> Printf.sprintf "Node (n + %d, %s)" i t))
    (chain ~init:"s" (fun _ c -> Printf.sprintf "String.trim (%s)" c))
    (chain ~init:"n" (fun i a -> Printf.sprintf "(%s) * 3 + %d" a i))

let%expect_test "deeply nested expressions" =
  Util.compile_and_run prog;
  [%expect {| 4498500 3000 0 12668 |}]

let%expect_test "deeply nested expressions, small bound" =
  (* The evaluation order is the same whatever the bound. *)
  List.iter
    (fun depth -> Util.compile_and_run ~flags:[ "--set"; "expr_depth=" ^ depth ] prog)
    [ "1"; "2"; "7" ];
  [%expect
    {|
    4498500 3000 0 12668

    4498500 3000 0 12668

    4498500 3000 0 12668
    |}]

let small_prog =
  {|
let list x = [ x + 1; x + 2; x + 3; x + 4; x + 5; x + 6; x + 7 ]

let calls x = sqrt (sqrt (sqrt (sqrt (sqrt (sqrt (sqrt x))))))

let arith x = (((((x * 3 + 1) * 5 + 2) * 7 + 3) * 9 + 4) * 11 + 5) * 13 + 6
|}

(* The bound is on the number of expressions inlined into one another,
   not on the number of levels of JavaScript syntax: an integer
   operation is two levels, for instance. *)
let print_small flags =
  let p = Util.compile_and_parse ~flags small_prog in
  List.iter (fun f -> Util.print_fun_decl p (Some f)) [ "list"; "calls"; "arith" ]

let%expect_test "default bound" =
  print_small [];
  [%expect
    {|
    function list(x){
     return [0,
             x + 1 | 0,
             [0,
              x + 2 | 0,
              [0,
               x + 3 | 0,
               [0, x + 4 | 0, [0, x + 5 | 0, [0, x + 6 | 0, [0, x + 7 | 0, 0]]]]]]];
    }
    //end
    function calls(x){
     return Math.sqrt
             (Math.sqrt(Math.sqrt(Math.sqrt(Math.sqrt(Math.sqrt(Math.sqrt(x)))))));
    }
    //end
    function arith(x){
     return (((((((((((x * 3 | 0) + 1 | 0) * 5 | 0) + 2 | 0) * 7 | 0) + 3 | 0) * 9
            | 0)
            + 4
            | 0)
            * 11
            | 0)
            + 5
            | 0)
            * 13
            | 0)
            + 6
            | 0;
    }
    //end
    |}]

let%expect_test "small bound" =
  print_small [ "--set"; "expr_depth=3" ];
  [%expect
    {|
    function list(x){
     var
      _a_ = [0, x + 5 | 0, [0, x + 6 | 0, [0, x + 7 | 0, 0]]],
      _a_ = [0, x + 2 | 0, [0, x + 3 | 0, [0, x + 4 | 0, _a_]]];
     return [0, x + 1 | 0, _a_];
    }
    //end
    function calls(x){
     var _a_ = Math.sqrt(Math.sqrt(Math.sqrt(Math.sqrt(x))));
     return Math.sqrt(Math.sqrt(Math.sqrt(_a_)));
    }
    //end
    function arith(x){
     var
      _a_ = (((x * 3 | 0) + 1 | 0) * 5 | 0) + 2 | 0,
      _a_ = (((_a_ * 7 | 0) + 3 | 0) * 9 | 0) + 4 | 0,
      _a_ = (((_a_ * 11 | 0) + 5 | 0) * 13 | 0) + 6 | 0;
     return _a_;
    }
    //end
    |}]

(* Blocks whose fields are variables or constants are considered as
   constants by the constant sinking pass, which inlines them at their
   use when they are used once: it should not undo the bound. *)

let max_array_nesting p =
  let open Js_of_ocaml_compiler in
  let depth = ref 0 in
  let max_depth = ref 0 in
  let o =
    object
      inherit Js_traverse.iter as super

      method! expression e =
        match e with
        | Javascript.EArr _ ->
            incr depth;
            max_depth := max !max_depth !depth;
            super#expression e;
            decr depth
        | _ -> super#expression e
    end
  in
  o#program p;
  !max_depth

let%expect_test "list of variables" =
  let prog =
    Printf.sprintf
      {|
let x = Sys.argv
let l = [ %s ]
let () = Printf.printf "%%d\n" (List.length l)
|}
      (String.concat "; " (List.init n (fun _ -> "x")))
  in
  let p = Util.compile_and_parse_whole_program prog in
  Printf.printf "bounded: %b\n" (max_array_nesting p < 200);
  [%expect {| bounded: true |}];
  Util.compile_and_run prog;
  [%expect {| 3000 |}]

(* Constants are a single expression: the code generator splits the
   deep ones into pieces bound to variables, and the constant sinking
   pass should not put all the pieces back together. *)

let%expect_test "deeply nested constant" =
  let prog =
    Printf.sprintf
      {|
(* Not the shape of a list, which would be built from a flat array *)
type t = Leaf | Node of t * int

let rec size = function Leaf -> 0 | Node (t, _) -> 1 + size t

let t = %s

let () = Printf.printf "%%d\n" (size (Sys.opaque_identity t))
|}
      (chain ~init:"Leaf" (fun i t -> Printf.sprintf "Node (%s, %d)" t i))
  in
  let p = Util.compile_and_parse_whole_program prog in
  Printf.printf "bounded: %b\n" (max_array_nesting p < 200);
  [%expect {| bounded: true |}];
  Util.compile_and_run prog;
  [%expect {| 3000 |}]

(* A long constant list is built from a flat array *)
let%expect_test "long constant list" =
  let prog =
    Printf.sprintf
      {|
let l = [ %s ]

let () = Printf.printf "%%d\n" (List.fold_left (+) 0 (Sys.opaque_identity l))
|}
      (String.concat "; " (List.init n string_of_int))
  in
  let p = Util.compile_and_parse_whole_program prog in
  Printf.printf "bounded: %b\n" (max_array_nesting p < 10);
  [%expect {| bounded: true |}];
  Util.compile_and_run prog;
  [%expect {| 4498500 |}]

let small_constant = {|
let c = 1, (2, (3, (4, (5, (6, (7, (8, 9)))))))
|}

let print_small_constant flags =
  Util.print_program (Util.compile_and_parse ~flags small_constant)

let%expect_test "constant, default bound" =
  print_small_constant [];
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var runtime = globalThis.jsoo_runtime;
       runtime.caml_register_global
        ([0, [0, 1, [0, 2, [0, 3, [0, 4, [0, 5, [0, 6, [0, 7, [0, 8, 9]]]]]]]]],
         "Test");
       return;
      }
      (globalThis));
    //end
    |}]

let%expect_test "constant, split by the code generator" =
  print_small_constant [ "--set"; "expr_depth=2"; "--disable"; "constant-sinking" ];
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var
        runtime = globalThis.jsoo_runtime,
        _a_ = [0, 7, [0, 8, 9]],
        _a_ = [0, 4, [0, 5, [0, 6, _a_]]],
        c = [0, 1, [0, 2, [0, 3, _a_]]],
        Test = [0, c];
       runtime.caml_register_global(Test, "Test");
       return;
      }
      (globalThis));
    //end
    |}]

(* The constant sinking pass does not put the pieces back together *)
let%expect_test "constant, pieces kept apart" =
  print_small_constant [ "--set"; "expr_depth=2" ];
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var
        runtime = globalThis.jsoo_runtime,
        _a_ = [0, 7, [0, 8, 9]],
        _a_ = [0, 4, [0, 5, [0, 6, _a_]]],
        c = [0, 1, [0, 2, [0, 3, _a_]]],
        Test = [0, c];
       runtime.caml_register_global(Test, "Test");
       return;
      }
      (globalThis));
    //end
    |}]

(* The nesting of a constant list is not bounded this way: past some
   length, it is built from a flat array. *)

let small_list = {|
let l = [ 1; 2; 3; 4 ]
|}

let print_small_list flags = Util.print_program (Util.compile_and_parse ~flags small_list)

let%expect_test "constant list, default length" =
  print_small_list [];
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var runtime = globalThis.jsoo_runtime;
       runtime.caml_register_global
        ([0, [0, 1, [0, 2, [0, 3, [0, 4, 0]]]]], "Test");
       return;
      }
      (globalThis));
    //end
    |}]

let%expect_test "constant list, small length" =
  print_small_list [ "--set"; "cst_list_size=3" ];
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var
        runtime = globalThis.jsoo_runtime,
        caml_list_of_js_array = runtime.caml_list_of_js_array,
        l = caml_list_of_js_array([1, 2, 3, 4]);
       runtime.caml_register_global([0, l], "Test");
       return;
      }
      (globalThis));
    //end
    |}]
