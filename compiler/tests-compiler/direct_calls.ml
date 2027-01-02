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

open Util

let%expect_test "direct calls without --effects=cps" =
  let code =
    compile_and_parse
      {|
         let l = ref []

         (* Arity of the argument of a function / direct call *)
         let test1 () =
           let f g x =
             l := (fun () -> ()) :: !l; (* pervent inlining *)
             try g x with e -> raise e in
           ignore (f (fun x -> x + 1) 7);
           ignore (f (fun x -> x *. 2.) 4.)

         (* Arity of the argument of a function / CPS call *)
         let test2 () =
           let f g x =
             l := (fun () -> ()) :: !l; (* pervent inlining *)
             try g x with e -> raise e in
           ignore (f (fun x -> x + 1) 7);
           ignore (f (fun x -> x ^ "a") "a")

         (* Arity of functions in a functor / direct call *)
         let test3 x =
       let module F(_ : sig end) = struct
         let r = ref 0
         let () = for _ = 0 to 2 do incr r done (* pervent inlining *)
         let f x = x + 1
       end in
           let module M1 = F (struct end) in
           let module M2 = F (struct end) in
           (M1.f 1, M2.f 2)

         (* Arity of functions in a functor / CPS call *)
         let test4 x =
           let module F(_ : sig end) =
             struct
               let r = ref 0
               let () = for _ = 0 to 2 do incr r done (* pervent inlining *)
               let f x = Printf.printf "%d" x
             end in
           let module M1 = F (struct end) in
           let module M2 = F (struct end) in
           M1.f 1; M2.f 2
|}
  in
  print_fun_decl code (Some "test1");
  print_fun_decl code (Some "test2");
  print_fun_decl code (Some "test3");
  print_fun_decl code (Some "test4");
  [%expect
    {|
    function test1(param){
     function f(g, x){
      l[1] = [0, function(param){return 0;}, l[1]];
      try{caml_call1(g, x); return;}
      catch(e$0){var e = caml_wrap_exception(e$0); caml_reraise_exn(e);}
     }
     f(function(x){return x + 1 | 0;}, 7);
     f(function(x){return x * 2.;}, 4.);
     return 0;
    }
    //end
    function test2(param){
     function f(g, x){
      l[1] = [0, function(param){return 0;}, l[1]];
      try{caml_call1(g, x); return;}
      catch(e$0){var e = caml_wrap_exception(e$0); caml_reraise_exn(e);}
     }
     f(function(x){return x + 1 | 0;}, 7);
     f(function(x){return caml_call2(Stdlib[28], x, cst_a);}, cst_a);
     return 0;
    }
    //end
    function test3(x){
     function F(symbol){
      var for$ = 0, r = [0, 0];
      for(;;){r[1]++; if(2 === for$) break; for$ = for$ + 1 | 0;}
      function f(x){return x + 1 | 0;}
      return [0, 0, f];
     }
     var M1 = F([0]), M2 = F([0]), _a_ = M2[2](2);
     return [0, M1[2](1), _a_];
    }
    //end
    function test4(x){
     function F(symbol){
      var for$ = 0, r = [0, 0];
      for(;;){r[1]++; if(2 === for$) break; for$ = for$ + 1 | 0;}
      function f(x){return caml_call2(Stdlib_Printf[2], _a_, x);}
      return [0, 0, f];
     }
     var M1 = F([0]), M2 = F([0]);
     M1[2](1);
     return M2[2](2);
    }
    //end
    |}]

(* With OxCaml, functions containing only calls proven unable to perform an
   effect stay in direct style (see the unyielding tests). Disable this so
   that the output is the same as with mainstream OCaml. *)
let flags =
  if Js_of_ocaml_compiler.Config.oxcaml
  then [ "--disable"; "oxcaml-use-unyielding-debuginfo-for-effect-cps" ]
  else []

let%expect_test "direct calls with --effects=cps" =
  let code =
    compile_and_parse
      ~flags
      ~effects:`Cps
      {|
         let l = ref []

         (* Arity of the argument of a function / direct call *)
         let test1 () =
           let f g x =
             l := (fun () -> ()) :: !l; (* pervent inlining *)
             try g x with e -> raise e in
           ignore (f (fun x -> x + 1) 7);
           ignore (f (fun x -> x *. 2.) 4.)

         (* Arity of the argument of a function / CPS call *)
         let test2 () =
           let f g x =
             l := (fun () -> ()) :: !l; (* pervent inlining *)
             try g x with e -> raise e in
           ignore (f (fun x -> x + 1) 7);
           ignore (f (fun x -> x ^ "a") "a")

         (* Arity of functions in a functor / direct call *)
         let test3 x =
       let module F(_ : sig end) = struct
         let r = ref 0
         let () = for _ = 0 to 2 do incr r done (* pervent inlining *)
         let f x = x + 1
       end in
           let module M1 = F (struct end) in
           let module M2 = F (struct end) in
           (M1.f 1, M2.f 2)

         (* Arity of functions in a functor / CPS call *)
         let test4 x =
           let module F(_ : sig end) =
             struct
               let r = ref 0
               let () = for _ = 0 to 2 do incr r done (* pervent inlining *)
               let f x = Printf.printf "%d" x
             end in
           let module M1 = F (struct end) in
           let module M2 = F (struct end) in
           M1.f 1; M2.f 2
|}
  in
  print_fun_decl code (Some "test1");
  print_fun_decl code (Some "test2");
  print_fun_decl code (Some "test3");
  print_fun_decl code (Some "test4");
  [%expect
    {|
    function test1(param, cont){
     function f(g, x){
      l[1] = [0, function(param, cont){return cont(0);}, l[1]];
      try{g(); return;}
      catch(e$0){var e = caml_wrap_exception(e$0); caml_reraise_exn(e);}
     }
     f(function(x){});
     f(function(x){});
     return cont(0);
    }
    //end
    function test2(param, cont){
     function f(g, x, cont){
      l[1] = [0, function(param, cont){return cont(0);}, l[1]];
      runtime.caml_push_trap
       (function(e){
         var raise = caml_pop_trap(), e$0 = caml_maybe_attach_backtrace(e, 0);
         return raise(e$0);
        });
      return caml_exact_trampoline_cps_call
              (g, x, function(_a_){caml_pop_trap(); return cont();});
     }
     return caml_exact_trampoline_cps_call$0
             (f,
              function(x, cont){return cont();},
              7,
              function(_a_){
               return caml_exact_trampoline_cps_call$0
                       (f,
                        function(x, cont){
                         return caml_trampoline_cps_call3(Stdlib[28], x, cst_a, cont);
                        },
                        cst_a,
                        function(_a_){return cont(0);});
              });
    }
    //end
    function test3(x, cont){
     function F(symbol){
      var for$ = 0, r = [0, 0];
      for(;;){r[1]++; if(2 === for$) break; for$ = for$ + 1 | 0;}
      function f(x){return x + 1 | 0;}
      return [0, 0, f];
     }
     var M1 = F(), M2 = F(), _a_ = M2[2](2);
     return cont([0, M1[2](1), _a_]);
    }
    //end
    function test4(x, cont){
     function F(symbol){
      var for$ = 0, r = [0, 0];
      for(;;){r[1]++; if(2 === for$) break; for$ = for$ + 1 | 0;}
      function f(x, cont){
       return caml_trampoline_cps_call3(Stdlib_Printf[2], _a_, x, cont);
      }
      return [0, 0, f];
     }
     var M1 = F(), M2 = F();
     return caml_exact_trampoline_cps_call
             (M1[2],
              1,
              function(_a_){
               return caml_exact_trampoline_cps_call(M2[2], 2, cont);
              });
    }
    //end
    |}]

(* With [--enable callgen], calls to unknown functions check the arity
   inline. The callee may then be any JavaScript function, so it is called
   without receiver, as [caml_callN] does. *)
let%expect_test "unknown calls through a block field with --enable callgen" =
  let code =
    compile_and_parse
      ~flags:[ "--enable"; "callgen" ]
      {|
         module type S = sig val f : int -> int end
         let test (module X : S) = X.f 1
|}
  in
  print_fun_decl code (Some "test");
  [%expect
    {|
    function test(X){
     var _a_ = X[1];
     return (_a_.l >= 0 ? _a_.l : _a_.l = _a_.length) === 1
             ? _a_(1)
             : runtime.caml_call_gen(_a_, [1]);
    }
    //end
    |}]
