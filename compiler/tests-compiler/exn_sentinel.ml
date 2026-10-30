(* Js_of_ocaml compiler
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
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(* Functions called under an exception handler signal exceptions by
   returning a sentinel value (see [Raising_calls]) *)

open! Util

(* In OxCaml, raise is always reraise, which changes the generated code. *)
[@@@if not oxcaml]

let prog =
  {|
(* Exported, hence also called through closures: wrapped *)
let rec find x = function
  | [] -> raise Not_found
  | y :: r -> if x = y then y else find x r

(* A tail call to a raising function returns the sentinel as is *)
let find_pos x l = if x < 0 then raise Exit else find x l

let search x l = try find_pos x l with Not_found | Exit -> -1

(* Assert_failure is thrown, even from a raising function *)
let checked x l =
  if x > 100 then assert false;
  find x l

let check x l = try checked x l with Not_found -> -1

(* A raising function only called directly, called directly from
   enough places outside handlers to get a throwing wrapper *)
let direct l =
  let rec mem x = function
    | [] -> raise Not_found
    | y :: r -> if x = y then y else mem x r
  in
  let a = try mem 1 l with Not_found -> 0 in
  let b = mem 2 l in
  let c = mem 3 l in
  let d = mem 4 l in
  a + b + c + d

(* The exception is not used *)
let notrace x = try if x then raise_notrace Exit; 1 with _ -> 0

(* Mutually recursive raising functions *)
let rec count n = if n < 0 then raise Not_found else if n = 0 then 0 else 1 + count' (n - 1)
and count' n = 1 + count (n - 1)

let parity n = try count n with Not_found -> -1
|}

let%expect_test "generated code" =
  let program = compile_and_parse prog in
  print_program program;
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var
        runtime = globalThis.jsoo_runtime,
        caml_equal = runtime.caml_equal,
        caml_exn_sentinel = runtime.caml_exn_sentinel,
        caml_maybe_attach_backtrace = runtime.caml_maybe_attach_backtrace,
        caml_raise_exn_with_arg = runtime.caml_raise_exn_with_arg,
        caml_raise_sentinel = runtime.caml_raise_sentinel,
        caml_reraise_exn = runtime.caml_reraise_exn,
        caml_take_exn = runtime.caml_take_exn,
        caml_wrap_exception = runtime.caml_wrap_exception,
        Stdlib = runtime.caml_get_global("Stdlib"),
        Assert_failure = runtime.caml_get_global_predef("Assert_failure"),
        _a_ = [0, runtime.caml_string_of_jsbytes("test.ml"), 14, 18];
       function find$0(x, _a_){
        while(_a_){
         var r = _a_[2], y = _a_[1];
         if(caml_equal(x, y)) return y;
         _a_ = r;
        }
        return caml_raise_sentinel(caml_maybe_attach_backtrace(Stdlib[8], 1));
       }
       function find(x, _a_){
        _a_ = find$0(x, _a_);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function find_pos$0(x, l){
        return 0 <= x
                ? find$0(x, l)
                : caml_raise_sentinel(caml_maybe_attach_backtrace(Stdlib[3], 1));
       }
       function find_pos(x, l){
        var _a_ = find_pos$0(x, l);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function search(x, l){
        a:
        try{
         var _a_ = find_pos$0(x, l);
         if(_a_ === caml_exn_sentinel){var exn = caml_take_exn(); break a;}
         return _a_;
        }
        catch(exn$0){exn = caml_wrap_exception(exn$0);}
        if(exn !== Stdlib[8] && exn !== Stdlib[3]) caml_reraise_exn(exn);
        return - 1;
       }
       function checked$0(x, l){
        if(100 < x) caml_raise_exn_with_arg(Assert_failure, _a_);
        return find$0(x, l);
       }
       function checked(x, l){
        var _a_ = checked$0(x, l);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function check(x, l){
        a:
        try{
         var _a_ = checked$0(x, l);
         if(_a_ === caml_exn_sentinel){var exn = caml_take_exn(); break a;}
         return _a_;
        }
        catch(exn$0){exn = caml_wrap_exception(exn$0);}
        if(exn === Stdlib[8]) return - 1;
        caml_reraise_exn(exn);
       }
       function direct(l){
        function mem(x, _a_){
         while(_a_){
          var r = _a_[2], y = _a_[1];
          if(caml_equal(x, y)) return y;
          _a_ = r;
         }
         return caml_raise_sentinel(caml_maybe_attach_backtrace(Stdlib[8], 1));
        }
        function mem$0(x, _a_){
         _a_ = mem(x, _a_);
         if(_a_ === caml_exn_sentinel) throw caml_take_exn();
         return _a_;
        }
        a:
        {
         b:
         try{
          var _a_ = mem(1, l);
          if(_a_ === caml_exn_sentinel){var exn = caml_take_exn(); break b;}
          var a = _a_;
          break a;
         }
         catch(exn$0){exn = caml_wrap_exception(exn$0);}
         if(exn !== Stdlib[8]) caml_reraise_exn(exn);
         a = 0;
        }
        var b = mem$0(2, l), c = mem$0(3, l), d = mem$0(4, l);
        return ((a + b | 0) + c | 0) + d | 0;
       }
       function notrace(x){a: try{if(x) break a; return 1;}catch(exn){} return 0;}
       function count$1(n){
        if(0 > n)
         return caml_raise_sentinel(caml_maybe_attach_backtrace(Stdlib[8], 1));
        if(0 === n) return 0;
        var _a_ = count$2(n - 1 | 0);
        return _a_ === caml_exn_sentinel ? _a_ : 1 + _a_ | 0;
       }
       function count(n){
        var _a_ = count$1(n);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function count$2(n){
        var _a_ = count$1(n - 1 | 0);
        return _a_ === caml_exn_sentinel ? _a_ : 1 + _a_ | 0;
       }
       function count$0(n){
        var _a_ = count$2(n);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function parity(n){
        a:
        try{
         var _a_ = count$1(n);
         if(_a_ === caml_exn_sentinel){var exn = caml_take_exn(); break a;}
         return _a_;
        }
        catch(exn$0){exn = caml_wrap_exception(exn$0);}
        if(exn === Stdlib[8]) return - 1;
        caml_reraise_exn(exn);
       }
       runtime.caml_register_global
        ([0,
          find,
          find_pos,
          search,
          checked,
          check,
          direct,
          notrace,
          count,
          count$0,
          parity],
         "Test");
       return;
      }
      (globalThis));
    //end
    |}]

let%expect_test "run" =
  compile_and_run
    (prog
    ^ {|
let catch f = try string_of_int (f ()) with
  | Not_found -> "Not_found"
  | Exit -> "Exit"
  | Assert_failure _ -> "Assert_failure"

let l = [ 1; 2; 3; 4 ]

let () =
  let g = Sys.opaque_identity find in
  List.iter print_endline
    [ catch (fun () -> find 3 l)
    ; catch (fun () -> find 5 l)
    ; catch (fun () -> g 5 l)
    ; catch (fun () -> find_pos 5 l)
    ; catch (fun () -> find_pos (-1) l)
    ; catch (fun () -> search 2 l)
    ; catch (fun () -> search 5 l)
    ; catch (fun () -> search (-1) l)
    ; catch (fun () -> check 2 l)
    ; catch (fun () -> check 5 l)
    ; catch (fun () -> check 200 l)
    ; catch (fun () -> direct l)
    ; catch (fun () -> direct [ 2; 3; 4 ])
    ; catch (fun () -> direct [ 1; 2; 3 ])
    ; catch (fun () -> notrace true)
    ; catch (fun () -> notrace false)
    ; catch (fun () -> parity 4)
    ; catch (fun () -> parity 3)
    ; catch (fun () -> count 3)
    ; catch (fun () -> checked 200 l)
    ]
|}
    );
  [%expect
    {|
           3
           Not_found
           Not_found
           Not_found
           Exit
           2
           -1
           -1
           2
           -1
           Assert_failure
           10
           9
           Not_found
           0
           1
           4
           -1
           Not_found
           Assert_failure
           |}]

(* The body of a wrapped function called through a variable other than
   the function itself is retrieved from the wrapper *)
let prog' =
  {|
let rec find x = function
  | [] -> raise Not_found
  | y :: r -> if x = y then y else find x r

let rec apply h n x l =
  if n = 0
  then
    try
      let r = h x l in
      r
    with Not_found -> -1
  else
    let a = apply h (n - 1) (x + 1) l in
    let b = apply h (n - 1) x l in
    a + b

let () =
  (* [find] escapes *)
  let tbl = Hashtbl.create 1 in
  Hashtbl.add tbl 0 find;
  print_int (apply find 2 1 (Sys.opaque_identity [ 1; 2 ]));
  print_newline ();
  print_int (apply find 3 1 (Sys.opaque_identity [ 1 ]));
  print_newline ();
  print_int (try (Hashtbl.find tbl 0) 5 [ 1 ] with Not_found -> 7);
  print_newline ()
|}

let%expect_test "raising body" =
  let program = compile_and_parse_whole_program ~flags:[ "--opt"; "2" ] prog' in
  print_fun_decl program (Some "apply");
  [%expect
    {|
    function apply(h, n, x, l){
     if(0 !== n){
      var a = apply(h, n - 1 | 0, x + 1 | 0, l), b = apply(h, n - 1 | 0, x, l);
      return a + b | 0;
     }
     a:
     try{
      var h$0 = h.r, r = h$0(x, l);
      if(r === caml_exn_sentinel){var exn = caml_take_exn(); break a;}
      return r;
     }
     catch(exn$0){exn = caml_wrap_exception(exn$0);}
     if(exn === Not_found) return - 1;
     caml_reraise_exn(exn);
    }
    //end
    |}];
  compile_and_run ~flags:[ "--opt"; "2" ] prog';
  [%expect {|
           4
           -6
           7
           |}]

let prog'' =
  {|
let rec find x = function
  | [] -> raise Not_found
  | y :: r -> if x = y then y else find x r

(* Invalid_argument is thrown, even from a raising function. In a
   whole program, the analysis knows it comes from Stdlib. *)
let rec checked msg x l =
  if x < 0 then raise (Invalid_argument msg);
  if x > 100 then checked msg (x - 1) l else find x l

let () =
  print_int (try checked "a" (Sys.opaque_identity 1) [ 1 ] with Not_found -> -1);
  print_newline ();
  print_int (try checked "b" (Sys.opaque_identity 2) [ 1 ] with Not_found -> -1);
  print_newline ();
  print_int (try checked "c" (Sys.opaque_identity (-1)) [ 1 ] with Invalid_argument _ -> -2);
  print_newline ()
|}

let%expect_test "cold exception" =
  let program = compile_and_parse_whole_program prog'' in
  print_fun_decl program (Some "checked");
  [%expect
    {|
    function checked(msg, x$1, l){
     var x = x$1;
     for(;;){
      if(x < 0) caml_raise_exn_with_arg(Invalid_argument, msg);
      if(100 >= x){var param = l; break;}
      var x$0 = x - 1 | 0;
      x = x$0;
     }
     while(param){
      var r = param[2], y = param[1];
      if(caml_equal(x, y)) return y;
      param = r;
     }
     return caml_raise_sentinel(caml_maybe_attach_backtrace(Not_found, 1));
    }
    //end
    |}];
  compile_and_run prog'';
  [%expect {|
           1
           -1
           -2
           |}]

(* The argument of [raise_notrace] is evaluated even when the handler
   does not use the exception *)
let prog''' =
  {|
let r = ref 0
let g1 () = incr r; Exit
let g2 () = r := !r + 10; Not_found
let tbl = [| g1; g2 |]
let () =
  for i = 0 to 1 do
    let g = tbl.(Sys.opaque_identity i) in
    let x = try raise_notrace (g ()) with _ -> 0 in
    Printf.printf "%d %d\n" x !r
  done
|}

let%expect_test "side effect in raise_notrace argument" =
  compile_and_run prog''';
  [%expect {|
           0 1
           0 11
           |}]

(* A function which is not raising tests the result of a raising function
   it calls, and throws the pending exception through a runtime function *)
let prog_pending =
  {|
module M : sig
  val mem : int -> int list -> bool
  val pos : int -> int list -> int
end = struct
  let rec find x l =
    match l with
    | [] -> raise Not_found
    | y :: r -> if x = y then 0 else 1 + find x r

  let mem x l = try ignore (find x l); true with Not_found -> false

  let pos x l = if x < 0 then -1 else find x l + 1
end
|}

let%expect_test "pending exception thrown by a runtime function" =
  let program = compile_and_parse prog_pending in
  print_fun_decl program (Some "pos");
  [%expect
    {|
           function pos(x, l){
            if(0 > x) return - 1;
            var _a_ = find(x, l);
            if(_a_ === caml_exn_sentinel) caml_raise_pending_exn();
            return _a_ + 1 | 0;
           }
           //end
           |}]

(* Mutually recursive tail-recursive raising functions: [Generate_closure]
   rewrites the cycle into a trampoline, which propagates the sentinel as is *)
let prog_tc =
  {|
let rec even n = if n < 0 then raise Not_found else if n = 0 then 1 else odd (n - 1)
and odd n = if n = 0 then 0 else even (n - 1)

let check n = try even n with Not_found -> -1
|}

let%expect_test "mutually recursive tail calls" =
  let program = compile_and_parse prog_tc in
  print_program program;
  [%expect
    {|
    (function(globalThis){
       "use strict";
       var
        runtime = globalThis.jsoo_runtime,
        caml_exn_sentinel = runtime.caml_exn_sentinel,
        caml_maybe_attach_backtrace = runtime.caml_maybe_attach_backtrace,
        caml_raise_sentinel = runtime.caml_raise_sentinel,
        caml_reraise_exn = runtime.caml_reraise_exn,
        caml_take_exn = runtime.caml_take_exn,
        caml_trampoline = runtime.caml_trampoline,
        caml_trampoline_return = runtime.caml_trampoline_return,
        caml_wrap_exception = runtime.caml_wrap_exception,
        Stdlib = runtime.caml_get_global("Stdlib");
       function even$1(counter, n){
        if(0 > n)
         return caml_raise_sentinel(caml_maybe_attach_backtrace(Stdlib[8], 1));
        if(0 === n) return 1;
        var _a_ = n - 1 | 0;
        return counter < 50
                ? odd$1(counter + 1 | 0, _a_)
                : caml_trampoline_return(odd$1, [0, _a_]);
       }
       function even$0(n){return caml_trampoline(even$1(0, n));}
       function even(n){
        var _a_ = even$0(n);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function odd$1(counter, n){
        if(0 === n) return 0;
        var _a_ = n - 1 | 0;
        return counter < 50
                ? even$1(counter + 1 | 0, _a_)
                : caml_trampoline_return(even$1, [0, _a_]);
       }
       function odd$0(n){return caml_trampoline(odd$1(0, n));}
       function odd(n){
        var _a_ = odd$0(n);
        if(_a_ === caml_exn_sentinel) throw caml_take_exn();
        return _a_;
       }
       function check(n){
        a:
        try{
         var _a_ = even$0(n);
         if(_a_ === caml_exn_sentinel){var exn = caml_take_exn(); break a;}
         return _a_;
        }
        catch(exn$0){exn = caml_wrap_exception(exn$0);}
        if(exn === Stdlib[8]) return - 1;
        caml_reraise_exn(exn);
       }
       runtime.caml_register_global([0, even, odd, check], "Test");
       return;
      }
      (globalThis));
    //end
    |}];
  compile_and_run
    (prog_tc
    ^ {|
let () =
  let n = Sys.opaque_identity in
  List.iter
    (fun x -> Printf.printf "%d\n" x)
    [ check (n 4)
    ; check (n 3)
    ; check (n (-1))
    ; check (n 1000)
    ; check (n 1001)
    ; (try even (n (-1)) with Not_found -> -2)
    ];
  (* Force a raise after bouncing through the trampoline *)
  let rec f n = if n = 0 then raise Not_found else g (n - 1)
  and g n = if n = 0 then 0 else f (n - 1) in
  Printf.printf "%d\n" (try f (n 1000) with Not_found -> -3);
  Printf.printf "%d\n" (try f (n 1001) with Not_found -> -3)
|}
    );
  [%expect
    {|
           1
           0
           -1
           1
           0
           -2
           -3
           0
           |}]
