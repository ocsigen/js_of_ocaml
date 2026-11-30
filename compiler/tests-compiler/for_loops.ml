(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2026 Hugo Heuzard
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

(* Counting loops are emitted as [for(var i = lo; i <= hi; i++){...}].

   The tests are compiled without [--pretty], since named variables are
   otherwise not inlined, but with readable variable names. *)

open! Util

let prog =
  {|
let use : int -> unit = fun x -> print_int x; print_char ' '

(* Not [List.iter]: its index in the standard library depends on the version
   of OCaml *)
let rec iter f l = match l with [] -> () | x :: r -> f x; iter f r

let up a = for i = 0 to Array.length a - 1 do use a.(i) done

let down a = for i = Array.length a - 1 downto 0 do use a.(i) done

let bounds lo hi = for i = lo to hi do use i done

(* Constant bounds: the loop is not guarded *)
let fixed a =
  for i = 0 to 2 do use a.(i) done;
  for i = 3 downto 1 do use i done;
  for i = 5 to 6 do use i done

(* Not handled: in tail position, the loop is left with a [return] (as is
   the last loop above) *)
let fixed_tail () = for i = 0 to 2 do use i done

(* Nested loops *)
let nested n = for i = 1 to n do for j = i to n do use (i * j) done done

(* The loop variable is captured: the closure refers to a copy local to the
   loop body *)
let captured n =
  let l = ref [] in
  for i = 0 to n do l := (fun () -> i) :: !l done;
  iter (fun f -> use (f ())) !l

(* Same thing, without an accumulator *)
let registered = ref []

let register : (unit -> int) -> unit = fun f -> registered := f :: !registered

let captured' n =
  for i = 0 to n do register (fun () -> i) done;
  iter (fun f -> use (f ())) !registered

(* The loop has an accumulator, which is used afterwards *)
let sum a =
  let s = ref 0 in
  for i = 0 to Array.length a - 1 do s := !s + a.(i) done;
  !s

(* Two accumulators *)
let sum_prod a =
  let s = ref 0 and p = ref 1 in
  for i = 0 to Array.length a - 1 do
    s := !s + a.(i);
    p := !p * a.(i)
  done;
  !s - !p

(* The accumulator is not always updated *)
let sum_pos a =
  let s = ref 0 in
  for i = Array.length a - 1 downto 0 do if a.(i) > 0 then s := !s + a.(i) done;
  !s

(* Another exit *)
exception Found of int

let find a x =
  try
    for i = 0 to Array.length a - 1 do if a.(i) = x then raise (Found i) done;
    -1
  with Found i -> i

let () =
  let a = [| 1; 2; 3 |] in
  up a; up [||]; down a; down [||];
  bounds 3 5; bounds 5 3; bounds 4 4;
  bounds (max_int - 1) max_int; bounds min_int (min_int + 1);
  nested 3; captured 2; captured' 2;
  use (sum a); use (sum [||]); use (sum [| 7 |]);
  use (sum_prod a); use (sum_prod [||]); use (sum_prod [| 7; 2 |]);
  use (sum_pos a); use (sum_pos [||]); use (sum_pos [| -1; 5; -2 |]);
  use (find a 3); use (find a 4);
  fixed a; fixed_tail ();
  for i = max_int downto max_int - 1 do use i done;
  for i = min_int + 1 downto min_int do use i done
|}

let%expect_test "behaviour" =
  compile_and_run prog;
  [%expect
    {| 1 2 3 3 2 1 3 4 5 4 2147483646 2147483647 -2147483648 -2147483647 1 2 3 4 6 9 2 1 0 2 1 0 6 0 7 0 -1 -5 6 0 5 2 -1 1 2 3 3 2 1 5 6 0 1 2 2147483647 2147483646 -2147483647 -2147483648 |}]

let program =
  lazy (compile_and_parse ~pretty:false ~flags:[ "--disable"; "shortvar" ] prog)

let print name = print_fun_decl (Stdlib.Lazy.force program) (Some name)

let%expect_test "up" =
  print "up";
  [%expect
    {|
    function up(a){
     var b = a.length - 2 | 0;
     for(var i = 0; i <= b; i++) use(caml_check_bound(a, i)[i + 1]);
     return 0;
    }
    //end
    |}]

let%expect_test "down" =
  print "down";
  [%expect
    {|
    function down(a){
     var b = a.length - 2 | 0;
     for(; b >= 0; b--) use(caml_check_bound(a, b)[b + 1]);
     return 0;
    }
    //end
    |}]

let%expect_test "bounds" =
  print "bounds";
  [%expect
    {|
    function bounds(lo, hi){for(; lo <= hi; lo++) use(lo); return 0;}
    //end
    |}]

let%expect_test "constant bounds" =
  print "fixed";
  print "fixed_tail";
  [%expect
    {|
    function fixed(a){
     for(var i = 0; i <= 2; i++) use(caml_check_bound(a, i)[i + 1]);
     for(var a = 3; a >= 1; a--) use(a);
     a = 5;
     for(;;){use(a); if(6 === a) return 0; a = a + 1 | 0;}
    }
    //end
    function fixed_tail(a){
     a = 0;
     for(;;){use(a); if(2 === a) return 0; a = a + 1 | 0;}
    }
    //end
    |}]

let%expect_test "nested" =
  print "nested";
  [%expect
    {|
    function nested(n){
     for(var i = 1; i <= n; i++) for(var j = i; j <= n; j++) use(caml_mul(i, j));
     return 0;
    }
    //end
    |}]

let%expect_test "captured" =
  print "captured";
  [%expect
    {|
    function captured(n){
     for(var l = 0, i = 0; i <= n; i++){
      let i$0 = i;
      l = [0, function(param){return i$0;}, l];
     }
     while(l){i = l[2]; use(l[1](0)); l = i;}
     return 0;
    }
    //end
    |}]

let%expect_test "captured, no accumulator" =
  print "captured$0";
  [%expect
    {|
    function captured$0(n){
     for(var i = 0; i <= n; i++){
      let i$0 = i;
      register(function(param){return i$0;});
     }
     n = registered[1];
     while(n){i = n[2]; use(caml_call1(n[1], 0)); n = i;}
     return 0;
    }
    //end
    |}]

let%expect_test "accumulator" =
  print "sum";
  [%expect
    {|
    function sum(a){
     var b = a.length - 2 | 0;
     for(var s = 0, i = 0; i <= b; i++) s = s + caml_check_bound(a, i)[i + 1] | 0;
     return s;
    }
    //end
    |}]

let%expect_test "two accumulators" =
  print "sum_prod";
  [%expect
    {|
    function sum_prod(a){
     var b = a.length - 2 | 0;
     for(var p = 1, s = 0, i = 0; i <= b; i++){
      s = s + caml_check_bound(a, i)[i + 1] | 0;
      p = caml_mul(p, a[i + 1]);
     }
     return s - p | 0;
    }
    //end
    |}]

let%expect_test "conditional accumulator" =
  print "sum_pos";
  [%expect
    {|
    function sum_pos(a){
     var b = a.length - 2 | 0;
     for(var s = 0; b >= 0; b--)
      s =
       0 < caml_check_bound(a, b)[b + 1]
        ? s + caml_check_bound(a, b)[b + 1] | 0
        : s;
     return s;
    }
    //end
    |}]

(* OxCaml compiles the [raise] differently *)
let%expect_test ("other exit" [@when not oxcaml]) =
  print "find";
  [%expect
    {|
    function find(a, x){
     a:
     try{
      var exn = a.length - 2 | 0;
      for(var i = 0; i <= exn; i++)
       if(runtime.caml_equal(caml_check_bound(a, i)[i + 1], x)){
        exn = caml_maybe_attach_backtrace([0, Found, i], 1);
        break a;
       }
      return - 1;
     }
     catch(exn$0){exn = caml_wrap_exception(exn$0);}
     if(exn[1] === Found) return exn[2];
     caml_reraise_exn(exn);
    }
    //end
    |}]
