(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2019 Hugo Heuzard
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

let%expect_test "static eval of string get" =
  let program =
    compile_and_parse
      ~use_js_string:true
      {|
    let lr = ref []
    let black_box v = lr := (Obj.repr v) :: !lr

    let constant = "abcdefghijklmnopqrstuvwxyz"

    let call_with_char c = try black_box c with _ -> assert false

    let ex = call_with_char constant.[-10] ;;
    black_box ex
    let ax = call_with_char constant.[6]  ;;
    black_box ax
    let bx = call_with_char constant.[30] ;;
    black_box bx ;;
  |}
  in
  print_var_decl program "ex";
  print_var_decl program "ax";
  print_var_decl program "bx";
  [%expect
    {|
    var ex = call_with_char(caml_string_get(cst_abcdefghijklmnopqrstuvwxyz, - 10));
    //end
    var ax = call_with_char(103);
    //end
    var bx = call_with_char(caml_string_get(cst_abcdefghijklmnopqrstuvwxyz, 30));
    //end |}]

let%expect_test "static eval of string get" =
  let program =
    compile_and_parse
      ~use_js_string:false
      {|
    let lr = ref []
    let black_box v = lr := (Obj.repr v) :: !lr

    let constant = "abcdefghijklmnopqrstuvwxyz"

    let call_with_char c = try black_box c with _ -> assert false

    let ex = call_with_char constant.[-10] ;;
    black_box ex
    let ax = call_with_char constant.[6]  ;;
    black_box ax
    let bx = call_with_char constant.[30] ;;
    black_box bx ;;
  |}
  in
  print_var_decl program "ex";
  print_var_decl program "ax";
  print_var_decl program "bx";
  [%expect
    {|
    var ex = call_with_char(caml_string_get(constant, - 10));
    //end
    var ax = call_with_char(103);
    //end
    var bx = call_with_char(caml_string_get(constant, 30));
    //end |}]

let%expect_test "static eval of Sys.backend_type" =
  let program =
    compile_and_parse_whole_program
      {|
    exception Myfun of (unit -> int)
    let myfun () =
      let constant = match Sys.backend_type with
      | Other "js_of_ocaml" -> 42
      | Native -> 1
      | Bytecode -> 2
      | Other _ -> 3
      in
      constant
    let () = raise (Myfun myfun)
  |}
  in
  print_fun_decl program (Some "myfun");
  [%expect {|
    function myfun(param){return 42;}
    //end |}]

let%expect_test "static eval of string get" =
  let program =
    compile_and_parse
      {|

      type ('a, 'b) bucketlist =
        | Empty
        | Cons of { mutable key: 'a;
                    mutable data: 'b;
                    mutable next: ('a, 'b) bucketlist }

      let copy_bucketlist = function
        | Empty -> Empty
        | Cons {key; data; next} ->
            let rec loop prec = function
              | Empty -> ()
              | Cons {key; data; next} ->
                  let r = Cons {key; data; next} in
                  begin match prec with
                  | Empty -> assert false
                  | Cons prec ->  prec.next <- r
                  end;
                  loop r next
            in
            let r = Cons {key; data; next} in
            loop r next;
            r
  |}
  in
  print_fun_decl program (Some "copy_bucketlist");
  [%expect
    {|
    function copy_bucketlist(_a_){
     if(! _a_) return 0;
     var
      key = _a_[1],
      data = _a_[2],
      next = _a_[3],
      prec$1 = [0, key, data, next],
      prec = prec$1,
      _a_ = next;
     while(_a_){
      var
       key$0 = _a_[1],
       data$0 = _a_[2],
       next$0 = _a_[3],
       prec$0 = [0, key$0, data$0, next$0];
      prec[3] = prec$0;
      prec = prec$0;
      _a_ = next$0;
     }
     return prec$1;
    }
    //end
    |}]

let%expect_test "static eval of tags (optimized switch)" =
  let program =
    compile_and_parse
      {|

      type t = A | B | C of t | D of t | E of t

      let foobar =
        let x = if Random.int 3 > 1 then C (D A) else D (A) in
        match x with
        | A -> 1
        | B -> 2
        | C _
        | D _ -> 3
        | E _ -> 5

      let export = [|foobar;foobar|]
  |}
  in
  print_program program;
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var runtime = globalThis.jsoo_runtime;
       function caml_call1(f, a0){
        return (f.l >= 0 ? f.l : f.l = f.length) === 1
                ? f(a0)
                : runtime.caml_call_gen(f, [a0]);
       }
       var Stdlib_Random = runtime.caml_get_global("Stdlib__Random");
       caml_call1(Stdlib_Random[5], 3);
       var foobar = 3;
       runtime.caml_register_global([0, foobar, [0, foobar, foobar]], "Test");
       return;
      }
      (globalThis));
    //end
    |}]

let%expect_test "static eval of tags" =
  let program =
    compile_and_parse
      {|

      type t = A | B | C of t | D of t | E of t | F of t

      let foobar =
        let x = if Random.int 3 > 1 then C (D A) else D (A) in
        match x with
        | A -> 1
        | B -> 2
        | C _
        | D _ -> 3
        | E _ -> 5
        | F _ -> 7

      let export = [|foobar;foobar|]
  |}
  in
  print_program program;
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var runtime = globalThis.jsoo_runtime;
       function caml_call1(f, a0){
        return (f.l >= 0 ? f.l : f.l = f.length) === 1
                ? f(a0)
                : runtime.caml_call_gen(f, [a0]);
       }
       var Stdlib_Random = runtime.caml_get_global("Stdlib__Random");
       caml_call1(Stdlib_Random[5], 3);
       var foobar = 3;
       runtime.caml_register_global([0, foobar, [0, foobar, foobar]], "Test");
       return;
      }
      (globalThis));
    //end
    |}]

let%expect_test "static eval int prims" =
  let program =
    compile_and_parse
      {|

      let lt =
        let x = if Random.int 3 > 1 then 1 else 2 in
        x < 5

      let le =
         let x = if Random.int 3 > 1 then 1 else 2 in
         x <= 5

      let eq =
        let x = if Random.int 3 > 1 then 1 else 2 in
        x = 3

      let neq =
        let x = if Random.int 3 > 1 then 1 else 2 in
       x <> 3

      type ult = A | B | C | D

      let ult =
        let x = if Random.int 3 > 1 then A else D in
        match x with
        | A | D -> true
        | B | C -> false

      let export = [| lt; le; eq; neq; ult |]
  |}
  in
  print_program program;
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var runtime = globalThis.jsoo_runtime;
       function caml_call1(f, a0){
        return (f.l >= 0 ? f.l : f.l = f.length) === 1
                ? f(a0)
                : runtime.caml_call_gen(f, [a0]);
       }
       var Stdlib_Random = runtime.caml_get_global("Stdlib__Random");
       caml_call1(Stdlib_Random[5], 3);
       caml_call1(Stdlib_Random[5], 3);
       caml_call1(Stdlib_Random[5], 3);
       caml_call1(Stdlib_Random[5], 3);
       caml_call1(Stdlib_Random[5], 3);
       var lt = 1, le = 1, eq = 0, neq = 1, ult = 1;
       runtime.caml_register_global
        ([0, lt, le, eq, neq, ult, [0, lt, le, eq, neq, ult]], "Test");
       return;
      }
      (globalThis));
    //end
    |}]

(* Static evaluation of calls. The functions below are recursive so that the
   calls are not simply inlined. *)

let%expect_test "static eval of calls: constant and unknown arguments" =
  let prog =
    {|
    let rec fact n = if n <= 1 then 1 else n * fact (n - 1)
    let rec pick n b y = if n = 0 then (if b then 1 else y) else pick (n - 1) b y

    let test_fact () = fact 5
    (* The value of [y] is not needed *)
    let test_unknown y = pick 3 true y
    (* The value of [y] is needed: not evaluated *)
    let test_unknown_needed y = pick 3 false y

    let () =
      Printf.printf "%d %d %d\n" (test_fact ()) (test_unknown 7) (test_unknown_needed 7)
    |}
  in
  compile_and_run prog;
  [%expect {| 120 1 7 |}];
  let program = compile_and_parse prog in
  print_fun_decl program (Some "test_fact");
  print_fun_decl program (Some "test_unknown");
  print_fun_decl program (Some "test_unknown_needed");
  [%expect
    {|
    function test_fact(param){return 120;}
    //end
    function test_unknown(y){return 1;}
    //end
    function test_unknown_needed(y){return pick(3, 0, y);}
    //end
    |}]

let%expect_test "static eval of calls: allocated blocks" =
  let prog =
    {|
    let rec build n acc = if n = 0 then acc else build (n - 1) (ref n :: acc)
    let rec shared n = if n = 0 then (let r = ref 0 in (r, r)) else shared (n - 1)

    (* Each call allocates new references *)
    let test_fresh () =
      match build 1 [], build 1 [] with
      | [ a ], [ b ] -> incr a; !a, !b, a == b
      | _ -> assert false
    (* Sharing within a result is preserved *)
    let test_shared () =
      let a, b = shared 2 in
      incr a; !a, !b, a == b
    (* The result is too large to replace the call *)
    let test_large () = build 6 []

    let () =
      let p (a, b, c) = Printf.printf "%d %d %b\n" a b c in
      p (test_fresh ());
      p (test_shared ());
      Printf.printf "%d\n" (List.length (test_large ()))
    |}
  in
  compile_and_run prog;
  [%expect
    {|
    2 1 false
    1 1 true
    6
    |}];
  let program = compile_and_parse prog in
  print_fun_decl program (Some "test_fresh");
  print_fun_decl program (Some "test_shared");
  print_fun_decl program (Some "test_large");
  [%expect
    {|
    function test_fresh(_b_){
     var a = [0, 1];
     a[1]++;
     _b_ = 1;
     return [0, a[1], _b_, a === [0, _b_] ? 1 : 0];
    }
    //end
    function test_shared(param){
     var b = [0, 0];
     b[1]++;
     return [0, b[1], b[1], b === b ? 1 : 0];
    }
    //end
    function test_large(param){return build(6, 0);}
    //end
    |}]

let%expect_test "static eval of calls: giving up" =
  let prog =
    {|
    let rec count n = if n = 0 then 0 else 1 + count (n - 1)
    let rec check n = if n = 0 then raise Exit else if n = 1 then 7 else check (n - 1)
    let rec loud n = if n = 0 then (print_string "loud "; 0) else loud (n - 1)
    let r = ref 0
    let rec get n = if n = 0 then !r else get (n - 1)

    let test_small () = count 10
    (* Exceeds the evaluation budget *)
    let test_budget () = count 1000
    let test_no_raise () = check 3
    (* Raises an exception *)
    let test_raise () = check 0 [@@inline never]
    (* Has a side effect *)
    let test_effect () = loud 2
    (* Reads a mutable value *)
    let test_mutable () = get 2

    let () =
      r := 5;
      Printf.printf "%d %d %d " (test_small ()) (test_budget ()) (test_no_raise ());
      Printf.printf "%s " (try string_of_int (test_raise ()) with Exit -> "Exit");
      Printf.printf "%d " (test_effect ());
      Printf.printf "%d\n" (test_mutable ())
    |}
  in
  compile_and_run prog;
  [%expect {| 10 1000 7 Exit loud 0 5 |}];
  let program = compile_and_parse prog in
  print_fun_decl program (Some "test_small");
  print_fun_decl program (Some "test_budget");
  print_fun_decl program (Some "test_no_raise");
  print_fun_decl program (Some "test_effect");
  print_fun_decl program (Some "test_mutable");
  [%expect
    {|
    function test_small(param){return 10;}
    //end
    function test_budget(param){return count(1000);}
    //end
    function test_no_raise(param){return 7;}
    //end
    function test_effect(param){return loud(2);}
    //end
    function test_mutable(param){return get(2);}
    //end
    |}]

let%expect_test "static eval of calls: functor applied to empty modules" =
  let prog =
    {|
    external int_size : unit -> int = "%int_size"

    module Select (A : sig end) (B : sig end) = struct
      let v = if int_size () = 63 then 1 else 2
      let w = v, v + 1
    end
    module A = struct end
    module B = struct end
    module M = Select (A) (B)

    let test_functor () = M.v + snd M.w

    let () = Printf.printf "%d\n" (test_functor ())
    |}
  in
  compile_and_run prog;
  [%expect {| 5 |}];
  (* Without inlining, so that the functor application is not just inlined *)
  let program = compile_and_parse ~flags:[ "--disable"; "inline" ] prog in
  print_var_decl program "M";
  [%expect
    {|
    var M = [0, 2, [0, 2, 3]];
    //end
    |}]

let%expect_test "static eval of calls: JavaScript numbers" =
  (* Floats and boxed integers are JavaScript numbers: they pass the [IsInt]
     test and can be physically equal to an integer. *)
  let prog =
    {|
    let rec is_int n x = if n = 0 then Obj.is_int (Obj.repr x) else is_int (n - 1) x
    let rec phys_equal n x y =
      if n = 0 then Obj.repr x == Obj.repr y else phys_equal (n - 1) x y
    let rec tag n x = if n = 0 then Obj.tag (Obj.repr x) else tag (n - 1) x

    let test_is_int () = is_int 2 1, is_int 2 1.5, is_int 2 3l, is_int 2 "a"
    let test_phys_equal () =
      phys_equal 2 1 1, phys_equal 2 1 1., phys_equal 2 1 1l, phys_equal 2 0 "a"
    let test_tag () = tag 2 1, tag 2 "a", tag 2 (Some 1), tag 2 1.5

    let () =
      let a, b, c, d = test_is_int () in
      Printf.printf "%b %b %b %b\n" a b c d;
      let a, b, c, d = test_phys_equal () in
      Printf.printf "%b %b %b %b\n" a b c d;
      let a, b, c, d = test_tag () in
      Printf.printf "%d %d %d %d\n" a b c d
    |}
  in
  compile_and_run prog;
  [%expect
    {|
    true true true false
    true true true false
    1000 252 0 1000
    |}];
  let program = compile_and_parse prog in
  print_fun_decl program (Some "test_is_int");
  print_fun_decl program (Some "test_phys_equal");
  print_fun_decl program (Some "test_tag");
  [%expect
    {|
    function test_is_int(_b_){
     _b_ = is_int(2, 3);
     return [0, 1, is_int(2, 1.5), _b_, 0];
    }
    //end
    function test_phys_equal(_b_){
     _b_ = phys_equal(2, 1, 1);
     return [0, 1, phys_equal(2, 1, 1.), _b_, 0];
    }
    //end
    function test_tag(param){return [0, 1000, 252, 0, tag(2, 1.5)];}
    //end
    |}]
