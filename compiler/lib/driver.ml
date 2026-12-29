(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2010 Jérôme Vouillon
 * Laboratoire PPS - CNRS Université Paris Diderot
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
open! Stdlib

let debug = Debug.find "main"

let times = Debug.find "times"

type optimized_result =
  { program : Code.program
  ; variable_uses : Deadcode.variable_uses
  ; trampolined_calls : Effects.trampolined_calls
  ; in_cps : Effects.in_cps
  ; deadcode_sentinel : Code.Var.t
  ; shapes : Shape.t StringMap.t
  ; raising : Raising_calls.t
  }

let should_export = function
  | `Iife -> false
  | `Named _ | `Anonymous -> true

let tailcall p =
  if debug () then Format.eprintf "Tail-call optimization...@.";
  Tailcall.f p

let deadcode' p =
  if debug () then Format.eprintf "Dead-code...@.";
  let pure_fun = Pure_fun.f p in
  Deadcode.f pure_fun p

let deadcode p =
  let p = Deadcode.merge_blocks p in
  let p = Code.compact p in
  p

let inline profile p =
  if Config.Flag.deadcode ()
  then
    let p, live_vars = deadcode' p in
    if Config.Flag.inline ()
    then (
      if debug () then Format.eprintf "Inlining...@.";
      Inline.f ~profile p live_vars)
    else p
  else p

let specialize_1 (p, info) =
  if debug () then Format.eprintf "Specialize...@.";
  let return_values = Code.return_values p in
  let shape, set_shape =
    Flow.the_shape_of ~return_values ~pure:Pure_fun.empty ~blocks:false info
  in
  Specialize.f
    ~shape
    ~set_shape
    ~update_def:(fun x expr -> Flow.Info.update_def info x expr)
    p

let specialize_js ~named_value_lookups_known (p, info) =
  if debug () then Format.eprintf "Specialize js...@.";
  Specialize_js.f ~named_value_lookups_known info p

let specialize_js_once_before p =
  if debug () then Format.eprintf "Specialize js once...@.";
  Specialize_js.f_once_before p

let specialize_js_once_after p =
  if debug () then Format.eprintf "Specialize js once...@.";
  Specialize_js.f_once_after p

let clone_higher_order (profile : Profile.t) p =
  (* This is only useful when the global flow analysis keeps track of
     function parameters, which it does not in fast mode (at -O1) *)
  match Config.target (), profile with
  | `Wasm, (O2 | O3) when Config.Flag.clone_higher_order () ->
      if debug () then Format.eprintf "Clone higher-order functions...@.";
      Clone_higher_order.f p
  | `JavaScript, (O2 | O3)
    when Config.Flag.clone_higher_order () && Raising_calls.enabled () ->
      if debug () then Format.eprintf "Clone higher-order functions...@.";
      Clone_higher_order.f ~cold:(Raising_calls.cold_exceptions p) p
  | `Wasm, _ | `JavaScript, _ -> p

let specialize ~named_value_lookups_known (p, info) =
  let p = specialize_1 (p, info) in
  let p = specialize_js ~named_value_lookups_known (p, info) in
  p, info

let eval (p, info) = if Config.Flag.staticeval () then Eval.f info p, info else p, info

let cond_propagation p =
  if Config.Flag.cond_propagation () then Cond_propagation.f p else p

let flow p =
  if debug () then Format.eprintf "Data flow...@.";
  Flow.f p

let phi p =
  if debug () then Format.eprintf "Variable passing simplification...@.";
  Phisimpl.f p

let ( +> ) f g x = g (f x)

let collects_shapes ~shapes (p : Code.program) =
  if shapes
  then (
    let t = Timer.make () in
    let shapes = ref StringMap.empty in
    Code.Addr.Map.iter
      (fun _ block ->
        List.iter block.Code.body ~f:(fun i ->
            match i with
            | Code.Let
                ( _
                , Prim
                    ( Extern ("caml_register_global", _)
                    , [ Pv block; Pc (NativeString name) ] ) ) ->
                let name =
                  match name with
                  | Byte s | Utf (Utf8 s) -> s
                in
                shapes := StringMap.add name block !shapes
            | Code.Let
                ( _
                , Prim (Extern ("caml_register_global", _), [ Pv block; Pc (String name) ])
                ) ->
                (* Wasm *)
                shapes := StringMap.add name block !shapes
            | _ -> ()))
      p.blocks;
    let map =
      if StringMap.is_empty !shapes
      then StringMap.empty
      else
        let _, info = Flow.f p in
        let pure = Pure_fun.f p in
        let return_values = Code.return_values p in
        let shape, _set_shape =
          Flow.the_shape_of ~return_values ~pure ~blocks:true info
        in
        StringMap.filter_map
          (fun _ x ->
            let s = shape x in
            match s.desc with
            | Top -> None
            | Function _ | Block _ -> Some s)
          !shapes
    in
    if times () then Format.eprintf "  shapes: %a@." Timer.print t;
    map)
  else StringMap.empty

let effects_and_exact_calls
    ~keep_flow_data
    ~deadcode_sentinel
    ~shapes
    (profile : Profile.t)
    p =
  let fast =
    match Config.effects (), profile with
    | (`Cps | `Double_translation), _ -> false
    | _, (O2 | O3) -> false
    | _, O1 -> true
  in
  let specialize_exact_calls info p =
    Specialize.f
      ~shape:(fun f ->
        match Global_flow.function_arity info f with
        | None -> Shape.top
        | Some arity -> Shape.funct ~arity ~pure:false ~res:Shape.top)
      ~set_shape:(fun _ _ -> ())
      ~update_def:(fun x expr -> Global_flow.update_def info x expr)
      p
  in
  let p =
    (* Run exact call specialization before CPS (if it's enabled) so that the direct-style
       code produced by double translation receives the optimization. Since specialization
       rewrites the program and introduces fresh variables, the flow information used to
       drive it is computed separately and dropped; [Global_flow.f] runs again below on
       the rewritten program. *)
    match Config.effects () with
    | (`Cps | `Double_translation) when Config.Flag.optcall () ->
        let _, info = Global_flow.f ~fast p in
        specialize_exact_calls info p
    | `Cps | `Double_translation | `Disabled | `Jspi | `Native -> p
  in
  let global_flow_data = Global_flow.f ~fast p in
  let _, info = global_flow_data in
  let global_flow_data = if keep_flow_data then Some global_flow_data else None in
  let pure_fun = Pure_fun.f p in
  let p, live_vars =
    if Config.Flag.globaldeadcode () && Config.Flag.deadcode ()
    then
      let p = Global_deadcode.f pure_fun p ~deadcode_sentinel info in
      Deadcode.f pure_fun p
    else Deadcode.f pure_fun p
  in
  match Config.effects () with
  | `Cps | `Double_translation ->
      if debug () then Format.eprintf "Effects...@.";
      let shapes = collects_shapes ~shapes p in
      let p, trampolined_calls, in_cps = Effects.f ~flow_info:info ~live_vars p in
      let p =
        match Config.target () with
        | `Wasm -> p
        | `JavaScript -> Lambda_lifting.f p
      in
      p, trampolined_calls, in_cps, None, shapes
  | `Disabled | `Jspi | `Native ->
      let p = specialize_exact_calls info p in
      let shapes = collects_shapes ~shapes p in
      ( p
      , (Code.Var.Set.empty : Effects.trampolined_calls)
      , (Code.Var.Set.empty : Effects.in_cps)
      , global_flow_data
      , shapes )

let print p =
  if debug () then Code.Print.program Format.err_formatter (fun _ _ -> "") p;
  p

let stats = Debug.find "stats"

let rec loop max name round i (p : 'a) : 'a =
  let debug = times () || stats () in
  if debug then Format.eprintf "%s#%d...@." name i;
  let p' = round p in
  if i >= max
  then (
    if debug then Format.eprintf "%s#%d: couldn't reach fix point.@." name i;
    p')
  else if Code.equal p' p
  then (
    if debug then Format.eprintf "%s#%d: fix-point reached.@." name i;
    p')
  else loop max name round (i + 1) p'

let round ~named_value_lookups_known profile : 'a -> 'a =
  print
  +> tailcall
  +> Ref_unboxing.f
  +> (flow +> specialize ~named_value_lookups_known +> eval +> fst)
  +> inline profile
  +> phi
  +> deadcode

(* o1 *)

let o1 ~named_value_lookups_known =
  loop 2 "round" (round ~named_value_lookups_known Profile.O1) 1
  +> (flow +> specialize ~named_value_lookups_known +> eval +> fst)
  +> print

(* o2 *)

let o2 ~named_value_lookups_known =
  loop 10 "round" (round ~named_value_lookups_known Profile.O2) 1 +> print

(* o3 *)

let o3 ~named_value_lookups_known =
  loop 30 "round" (round ~named_value_lookups_known Profile.O3) 1 +> print

let generate
    ~exported_runtime
    ~wrap_with_fun
    ~warn_on_unhandled_effect
    { program
    ; variable_uses
    ; trampolined_calls
    ; deadcode_sentinel
    ; in_cps
    ; shapes = _
    ; raising
    } =
  if times () then Format.eprintf "Start Generation...@.";
  let should_export = should_export wrap_with_fun in
  Generate.f
    program
    ~exported_runtime
    ~live_vars:variable_uses
    ~trampolined_calls
    ~in_cps
    ~raising
    ~should_export
    ~warn_on_unhandled_effect
    ~deadcode_sentinel

let debug_linker = Debug.find "linker"

let extra_js_files =
  lazy
    (List.fold_left (Builtins.all ()) ~init:[] ~f:(fun acc file ->
         try
           let name = Builtins.File.name file in
           let ss =
             List.concat_map
               ~f:Linker.Fragment.provides
               (Linker.Fragment.parse_builtin file)
             |> StringSet.of_list
           in
           (name, ss) :: acc
         with _ -> acc))

let report_missing_primitives fmt missing =
  let missing =
    List.fold_left
      (Lazy.force extra_js_files)
      ~init:missing
      ~f:(fun missing (file, pro) ->
        let d = StringSet.inter missing pro in
        if not (StringSet.is_empty d)
        then (
          Format.fprintf fmt "Missing primitives provided by %s:@." file;
          StringSet.iter (fun nm -> Format.fprintf fmt "  %s@." nm) d;
          StringSet.diff missing pro)
        else missing)
  in
  if not (StringSet.is_empty missing)
  then (
    Format.fprintf fmt "Missing primitives:@.";
    StringSet.iter (fun nm -> Format.fprintf fmt "  %s@." nm) missing)

let gen_missing js missing =
  let open Javascript in
  let ident_s n = ident (Utf8_string.of_string_exn n) in
  let miss =
    StringSet.fold
      (fun prim acc ->
        let prim = Utf8_string.of_string_exn prim in
        let p = ident prim in
        ( p
        , ( ECond
              ( EBin
                  ( NotEqEq
                  , dot (EVar (ident Global_constant.global_object_)) prim
                  , EVar (ident_s "undefined") )
              , dot (EVar (ident Global_constant.global_object_)) prim
              , EFun
                  ( None
                  , fun_
                      []
                      [ ( Expression_statement
                            (call
                               (EVar (ident_s "caml_failwith"))
                               [ EBin
                                   ( Plus
                                   , EStr prim
                                   , EStr (Utf8_string.of_string_exn " not implemented")
                                   )
                               ]
                               N)
                        , N )
                      ]
                      N ) )
          , N ) )
        :: acc)
      missing
      []
  in
  if not (StringSet.is_empty missing)
  then
    Warning.warn
      `Missing_primitive
      "There are some missing primitives.\n\
       Dummy implementations (raising 'Failure' exception) will be used if they are not \
       available at runtime.\n\
       You can prevent the generation of dummy implementations with the commandline \
       option '--disable genprim'\n\
       %a"
      report_missing_primitives
      missing;
  (variable_declaration miss, N) :: js

let mark_start_of_generated_code = Debug.find ~even_if_quiet:true "mark-runtime-gen"

let link' ~export_runtime ~standalone ~link (js : Javascript.statement_list) :
    Linker.output =
  if (not export_runtime) && not standalone
  then { runtime_code = js; always_required_codes = [] }
  else
    let check_missing = standalone in
    let t = Timer.make () in
    if times () then Format.eprintf "Start Linking...@.";
    let js =
      if mark_start_of_generated_code ()
      then
        let open Javascript in
        ( Expression_statement
            (EStr
               (Utf8_string.of_string_exn ("--MARK--" ^ "start-of-jsoo-gen" ^ "--MARK--")))
        , N )
        :: js
      else js
    in
    let used =
      let all_provided = Linker.list_all () in
      let free =
        lazy
          (let free = ref StringSet.empty in
           let o =
             new Js_traverse.fast_freevar (fun s -> free := StringSet.add s !free)
           in
           o#program js;
           !free)
      in
      match link with
      | `All ->
          let prim = Primitive.get_external () in
          StringSet.union (StringSet.inter prim (Lazy.force free)) all_provided
      | `All_from from -> Linker.list_all ~from ()
      | `No -> StringSet.empty
      | `Needed ->
          let prim = Primitive.get_external () in
          let all_external = StringSet.union prim all_provided in
          StringSet.inter (Lazy.force free) all_external
    in
    let linkinfos =
      let from =
        match link with
        | `All_from l -> Some l
        | `All | `No | `Needed -> None
      in
      Linker.init ?from ()
    in
    let linkinfos, js =
      let linkinfos, missing = Linker.resolve_deps ~check_missing linkinfos used in
      (* gen_missing may use caml_failwith *)
      if (not (StringSet.is_empty missing)) && Config.Flag.genprim ()
      then
        let linkinfos, missing2 =
          Linker.resolve_deps
            ~check_missing
            linkinfos
            (StringSet.singleton "caml_failwith")
        in
        let missing = StringSet.union missing missing2 in
        linkinfos, gen_missing js missing
      else linkinfos, js
    in
    if times () then Format.eprintf "  linking: %a@." Timer.print t;
    let js =
      if export_runtime
      then
        let open Javascript in
        match Linker.all linkinfos with
        | [] -> js
        | all ->
            let all =
              List.map all ~f:(fun name ->
                  let name = Utf8_string.of_string_exn name in
                  Property (PNI name, EVar (ident name)))
              (* Separately compiled units are compiled without the runtime
                 files given to [build-runtime], so they refer to the
                 primitives defined in these files by the name used in the
                 OCaml code, which can be an alias. The builtin aliases
                 are resolved at compile time. *)
              @ List.map (Linker.user_aliases linkinfos) ~f:(fun (alias, name) ->
                  Property
                    ( PNI (Utf8_string.of_string_exn alias)
                    , EVar (ident (Utf8_string.of_string_exn name)) ))
            in
            (if standalone
             then
               ( Expression_statement
                   (EBin
                      ( Eq
                      , dot
                          (EVar (ident Global_constant.global_object_))
                          (Utf8_string.of_string_exn "jsoo_runtime")
                      , EObj all ))
               , N )
             else
               ( Expression_statement
                   (call
                      (dot
                         (EVar (ident (Utf8_string.of_string_exn "Object")))
                         (Utf8_string.of_string_exn "assign"))
                      [ dot
                          (EVar (ident Global_constant.global_object_))
                          (Utf8_string.of_string_exn "jsoo_runtime")
                      ; EObj all
                      ]
                      N)
               , N ))
            :: js
      else js
    in
    let missing = Linker.missing linkinfos in
    let output = Linker.link ~check_missing js linkinfos in
    if not (List.is_empty missing)
    then
      { output with
        runtime_code =
          (let open Javascript in
           ( Variable_statement
               ( Var
               , [ DeclPattern
                     ( ObjectBinding
                         { list =
                             List.map
                               ~f:(fun name ->
                                 let name = Utf8_string.of_string_exn name in
                                 Prop_ident (Prop_and_ident (ident name), None))
                               missing
                         ; rest = None
                         }
                     , ( dot
                           (EVar (ident Global_constant.global_object_))
                           (Utf8_string.of_string_exn "jsoo_runtime")
                       , N ) )
                 ] )
           , N )
           :: output.runtime_code)
      }
    else output

let check_js js =
  let t = Timer.make () in
  if times () then Format.eprintf "Start Checks...@.";
  let free = ref StringSet.empty in
  let o = new Js_traverse.fast_freevar (fun s -> free := StringSet.add s !free) in
  o#program js;
  let free = !free in
  let prim = Primitive.get_external () in
  let prov = Linker.list_all () in
  let all_external = StringSet.union prim prov in
  let missing = StringSet.inter free all_external in
  let missing = StringSet.diff missing Reserved.provided in
  let other = StringSet.diff free missing in
  if not (StringSet.is_empty missing)
  then
    Warning.warn
      `Missing_primitive
      "There are some missing primitives.\n%a"
      report_missing_primitives
      missing;
  let probably_prov = StringSet.inter other Reserved.provided in
  let other = StringSet.diff other probably_prov in
  if (not (StringSet.is_empty other)) && debug_linker ()
  then (
    Format.eprintf "Missing variables:@.";
    StringSet.iter (fun nm -> Format.eprintf "  %s@." nm) other);
  if (not (StringSet.is_empty probably_prov)) && debug_linker ()
  then (
    Format.eprintf "Variables provided by the browser:@.";
    StringSet.iter (fun nm -> Format.eprintf "  %s@." nm) probably_prov);
  if times () then Format.eprintf "  checks: %a@." Timer.print t;
  js

let name_variables js =
  let t = Timer.make () in
  if times () then Format.eprintf "Start naming variables...@.";
  let js =
    if Config.Flag.shortvar ()
    then (
      let t5 = Timer.make () in
      let js = (new Js_traverse.rename_variable ~esm:false)#program js in
      if times () then Format.eprintf "    shortten vars: %a@." Timer.print t5;
      js)
    else js
  in
  let js = Js_assign.program js in
  if times () then Format.eprintf "  coloring: %a@." Timer.print t;
  js

let output formatter ~source_map () js =
  let t = Timer.make () in
  if times () then Format.eprintf "Start Writing file...@.";
  let sm = Js_output.program formatter ~source_map js in
  if times () then Format.eprintf "  write: %a@." Timer.print t;
  sm

let pack ~wrap_with_fun ~standalone { Linker.runtime_code = js; always_required_codes } =
  let module J = Javascript in
  let t = Timer.make () in
  if times () then Format.eprintf "Start Optimizing js...@.";
  (* pre pack optim *)
  let js =
    if Config.Flag.share_constant ()
    then (
      let t1 = Timer.make () in
      let js = Js_traverse.share_constant js in
      if times () then Format.eprintf "    share constant: %a@." Timer.print t1;
      js)
    else js
  in
  let js =
    if Config.Flag.compact_vardecl ()
    then (
      let t2 = Timer.make () in
      let js = (new Js_traverse.compact_vardecl)#program js in
      if times () then Format.eprintf "    compact var decl: %a@." Timer.print t2;
      js)
    else js
  in
  let js = if Config.Flag.constant_sinking () then Js_constant_sinking.f js else js in
  (* pack *)
  let wrap_in_iife ~use_strict js =
    let var ident e = J.variable_declaration [ J.ident ident, (e, J.N) ], J.N in
    let expr e = J.Expression_statement e, J.N in
    let free = ref StringSet.empty in
    let o = new Js_traverse.fast_freevar (fun s -> free := StringSet.add s !free) in
    o#program js;
    let freenames = !free in
    let export_shim js =
      if StringSet.mem Global_constant.exports freenames
      then
        if should_export wrap_with_fun
        then var Global_constant.exports_ (J.EObj []) :: js
        else
          let export_node =
            let s =
              Printf.sprintf
                {|((typeof module === 'object' && module.exports) || %s)|}
                Global_constant.global_object
            in
            let lex = Parse_js.Lexer.of_string s in
            Parse_js.parse_expr lex
          in
          var Global_constant.exports_ export_node :: js
      else js
    in
    let old_global_object_shim js =
      if StringSet.mem Global_constant.old_global_object freenames
      then
        var
          Global_constant.old_global_object_
          (J.EVar (J.ident Global_constant.global_object_))
        :: js
      else js
    in

    let efun args body = J.EFun (None, J.fun_ args body J.U) in
    let sfun name args body = J.Function_declaration (name, J.fun_ args body J.U), J.U in
    let mk f =
      let js = export_shim js in
      let js = old_global_object_shim js in
      let js =
        if use_strict
        then expr (J.EStr (Utf8_string.of_string_exn "use strict")) :: js
        else js
      in
      f [ J.ident Global_constant.global_object_ ] js
    in
    match wrap_with_fun with
    | `Anonymous -> expr (mk efun)
    | `Named name ->
        let name = Utf8_string.of_string_exn name in
        mk (sfun (J.ident name))
    | `Iife ->
        expr (J.call (mk efun) [ J.EVar (J.ident Global_constant.global_object_) ] J.N)
  in
  let always_required_js =
    (* consider adding a comments in the generated file with original
       location. e.g.
       {v
          //# 1 myfile.js
       v}
    *)
    List.map
      always_required_codes
      ~f:(fun { Linker.program; filename = _; requires = _ } ->
        wrap_in_iife ~use_strict:false program)
  in
  let runtime_js = wrap_in_iife ~use_strict:(Config.Flag.strictmode ()) js in
  let js = always_required_js @ [ runtime_js ] in
  let js =
    match wrap_with_fun, standalone with
    | `Named name, (true | false) ->
        assert (J.is_ident name);
        let export_node =
          let s =
            Printf.sprintf
              {|
if (typeof module === 'object' && module.exports) {
  module['exports'] = %s;
}
|}
              name
          in
          let lex = Parse_js.Lexer.of_string s in
          Parse_js.parse `Script lex
        in
        js @ export_node
    | `Anonymous, _ -> js
    | `Iife, false -> js
    | `Iife, true ->
        let e =
          let s =
            {|
(function (Object) {
  typeof globalThis !== 'object' && (
    this ?
      get() :
      (Object.defineProperty(Object.prototype, '_T_', {
        configurable: true,
        get: get
      }), _T_)
  );
  function get() {
    var global = this || self;
    global.globalThis = global;
    delete Object.prototype._T_;
  }
}(Object));
|}
          in
          let lex = Parse_js.Lexer.of_string s in
          Parse_js.parse `Script lex
        in
        e @ js
  in
  if times () then Format.eprintf "  packing: %a@." Timer.print t;
  js

let simplify_js js =
  (* post pack optim *)
  let t = Timer.make () in
  let js = if Config.Flag.var_coalescing () then Js_variable_coalescing.f js else js in
  let t3 = Timer.make () in
  let js = (new Js_traverse.simpl)#program js in
  if times () then Format.eprintf "    simpl: %a@." Timer.print t3;
  let t4 = Timer.make () in
  let js = (new Js_traverse.clean)#program js in
  if times () then Format.eprintf "    clean: %a@." Timer.print t4;
  if times () then Format.eprintf "  optimizing: %a@." Timer.print t;
  js

let configure formatter =
  let pretty = Config.Flag.pretty () in
  Pretty_print.set_compact formatter (not pretty)

let link_and_pack ?(standalone = true) ?(wrap_with_fun = `Iife) ?(link = `No) p =
  let export_runtime =
    match link with
    | `All | `All_from _ -> true
    | `Needed | `No -> false
  in
  p
  |> link' ~export_runtime ~standalone ~link
  |> pack ~wrap_with_fun ~standalone
  |> check_js

(* Remove the bound checks the range analysis proves unnecessary. The full
   analysis only runs from [--opt 2], as for Wasm; a cheaper one, which does
   not need the flow information, is used with [--opt 1]. *)
let int_range_js profile =
  if
    Config.Flag.int_range ()
    &&
    match Config.target () with
    | `JavaScript -> true
    | `Wasm -> false
  then
    match (profile : Profile.t) with
    | O1 -> `Fast
    | O2 | O3 -> `Full
  else `No

(* The range analysis assumes that the length of an array never changes.
   Before OCaml 5.0, [Obj.truncate] shrinks an array in place. The checks of
   array accesses are then only removed when the whole program is known and
   does not use it. *)
let fixed_array_length ~whole_program p =
  Ocaml_version.compare Ocaml_version.current [ 5; 0 ] >= 0
  || whole_program
     && not
          (Code.Addr.Map.exists
             (fun _ block ->
               List.exists
                 ~f:(fun i ->
                   match i with
                   | Code.Let (_, Prim (Extern ("caml_obj_truncate", _), _)) -> true
                   | _ -> false)
                 block.Code.body)
             p.Code.blocks)

let remove_bound_checks_fast ~whole_program p =
  let t = Timer.make () in
  let arrays = fixed_array_length ~whole_program p in
  let p = Bound_checks.f ~arrays ~ranges:(Int_range.fast p) p in
  if times () then Format.eprintf "  range analysis: %a@." Timer.print t;
  p

(* The flow information of the program after the CPS transformation (see
   [optimize]) *)
let cps_global_flow ~in_cps ~profile p =
  let cps_calls =
    (* With double translation, CPS calls may call functions without
       CPS version (see [Global_flow.called_version]) *)
    match Config.effects () with
    | `Double_translation -> in_cps
    | `Disabled | `Cps | `Jspi | `Native -> Code.Var.Set.empty
  in
  let fast =
    match (profile : Profile.t) with
    | O1 -> true
    | O2 | O3 -> false
  in
  Global_flow.f ~cps_calls ~fast p

(* The flow information must be the one of the program [p] *)
let remove_bound_checks ~whole_program (global_flow_state, global_flow_info) p =
  let t = Timer.make () in
  let ranges = Int_range.f ~global_flow_state ~global_flow_info p in
  let arrays = fixed_array_length ~whole_program p in
  let p = Bound_checks.f ~arrays ~ranges p in
  if times () then Format.eprintf "  range analysis: %a@." Timer.print t;
  p

let optimize ~shapes ~profile ~keep_flow_data ~named_value_lookups_known p =
  let exn_sentinel = Raising_calls.enabled () in
  (* All the names looked up are only known for a whole-program executable
     which cannot load code later *)
  let whole_program = named_value_lookups_known in
  let int_range_fast, int_range_js =
    match int_range_js profile with
    | `No -> false, false
    | `Fast -> true, false
    | `Full -> false, true
  in
  let deadcode_sentinel =
    (* If deadcode is disabled, this field is just fresh variable *)
    Code.Var.fresh_n "dummy"
  in
  let opt =
    Specialize.switches
    +> cond_propagation
    +> specialize_js_once_before
    +> (match (profile : Profile.t) with
      | O1 -> o1 ~named_value_lookups_known
      | O2 -> o2 ~named_value_lookups_known
      | O3 -> o3 ~named_value_lookups_known)
    +> specialize_js_once_after
    +> clone_higher_order profile
    (* Second run of [cond_propagation], for the opportunities exposed by the
       optimization rounds. For JavaScript, it comes just before the last dead
       code elimination (see below). For Wasm, it must come before
       [effects_and_exact_calls]: the Wasm backend reuses the flow information
       computed there, which knows nothing about the variables this pass
       introduces. *)
    +> (match Config.target () with
      | `Wasm -> cond_propagation
      | `JavaScript -> Fun.id)
    +> effects_and_exact_calls
         ~keep_flow_data:(keep_flow_data || exn_sentinel || int_range_js)
         ~deadcode_sentinel
         ~shapes
         profile
  in
  if times () then Format.eprintf "Start Optimizing...@.";
  let t = Timer.make () in
  let p, trampolined_calls, in_cps, global_flow_info, shapes = opt p in
  let p =
    match Config.effects (), global_flow_info with
    | `Disabled, Some data when int_range_js ->
        (* Removing a check only substitutes the array for the result of
           the check: the flow information remains valid for
           [Raising_calls] *)
        remove_bound_checks ~whole_program data p
    | `Disabled, _ when int_range_fast -> remove_bound_checks_fast ~whole_program p
    | (`Disabled | `Cps | `Double_translation | `Jspi | `Native), _ ->
        (* With effects, the bound checks are removed below, with the flow
           information of the transformed program *)
        p
  in
  let p, raising =
    match Config.target (), Config.effects () with
    | `JavaScript, `Disabled ->
        (* Run [Raising_calls] before [Generate_closure], while
           [global_flow_info] is still up to date. [caml_trampoline]
           propagates [caml_exn_sentinel] as is, so mutually recursive
           tail-call groups rewritten into trampolines still signal
           exceptions via the sentinel. *)
        let p, raising =
          if exn_sentinel
          then
            let info =
              match global_flow_info with
              | Some (_, info) -> info
              | None -> assert false
            in
            Raising_calls.f ~in_cps ~trampolined_calls p info
          else p, Raising_calls.empty
        in
        let raising_funcs = ref raising.raising_funcs in
        let p =
          Generate_closure.f
            ~trampolined_calls
            ~on_split:(fun f new_f ->
              if Code.Var.Set.mem f !raising_funcs
              then
                raising_funcs :=
                  Code.Var.Set.add new_f (Code.Var.Set.remove f !raising_funcs))
            p
        in
        p, { raising with raising_funcs = !raising_funcs }
    | `JavaScript, (`Cps | `Double_translation) ->
        let p =
          match Config.effects () with
          | `Double_translation -> Generate_closure.f ~trampolined_calls p
          | `Cps -> p
          | `Disabled | `Jspi | `Native -> assert false
        in
        (* With effects, the flow information is computed again on the
           transformed program (as for Wasm, see [optimize_for_wasm]), in
           fast mode at -O1, as without effects *)
        let global_flow_data =
          if exn_sentinel || int_range_js
          then Some (cps_global_flow ~in_cps ~profile p)
          else None
        in
        let p =
          match global_flow_data with
          | Some data when int_range_js -> remove_bound_checks ~whole_program data p
          | Some _ | None ->
              if int_range_fast then remove_bound_checks_fast ~whole_program p else p
        in
        let p, raising =
          match global_flow_data with
          | Some (_, info) when exn_sentinel ->
              Raising_calls.f ~in_cps ~trampolined_calls p info
          | Some _ | None -> p, Raising_calls.empty
        in
        p, raising
    | `Wasm, (`Disabled | `Jspi | `Cps | `Double_translation | `Native) ->
        p, Raising_calls.empty
    | `JavaScript, (`Jspi | `Native) -> assert false
  in
  let p =
    (* [Raising_calls] is not affected: this only substitutes a fresh
       variable, bound to a constant, for some uses of a tested variable *)
    match Config.target () with
    | `JavaScript -> cond_propagation p
    | `Wasm -> p
  in
  let program, variable_uses = deadcode' p in
  let () = if times () then Format.eprintf " optimizations : %a@." Timer.print t in
  ( { program
    ; variable_uses
    ; trampolined_calls
    ; in_cps
    ; deadcode_sentinel
    ; shapes
    ; raising
    }
  , if keep_flow_data then global_flow_info else None )

let optimize_for_wasm ~shapes ~profile p =
  let optimized_code, global_flow_data =
    (* The lookups performed by the Wasm runtime are not known, and
       separately compiled units may be linked with stubs not seen here. *)
    optimize ~shapes ~profile ~keep_flow_data:true ~named_value_lookups_known:false p
  in
  ( optimized_code
  , match global_flow_data with
    | Some data -> data
    | None ->
        let cps_calls =
          (* With double translation, CPS calls may call functions without
             CPS version (see [Global_flow.called_version]) *)
          match Config.effects () with
          | `Double_translation -> optimized_code.in_cps
          | `Disabled | `Cps | `Jspi | `Native -> Code.Var.Set.empty
        in
        Global_flow.f ~cps_calls ~fast:false optimized_code.program )

let full
    ~standalone
    ~wrap_with_fun
    ~shapes
    ~profile
    ~link
    ~named_value_lookups_known
    ~source_map
    ~formatter
    p =
  let optimized_code, _ =
    optimize ~shapes ~profile ~keep_flow_data:false ~named_value_lookups_known p
  in
  let exported_runtime = not standalone in
  let emit formatter =
    generate ~exported_runtime ~wrap_with_fun ~warn_on_unhandled_effect:standalone
    +> link_and_pack ~standalone ~wrap_with_fun ~link
    +> simplify_js
    +> name_variables
    +> output formatter ~source_map ()
  in
  let shapes_v = optimized_code.shapes in
  StringMap.iter
    (fun name shape ->
      if shapes
      then
        Pretty_print.string
          formatter
          (Printf.sprintf "//# shape: %s:%s\n" name (Shape.to_string shape)))
    shapes_v;
  emit formatter optimized_code, shapes_v

let full_no_source_map ~formatter ~shapes ~standalone ~wrap_with_fun ~profile ~link p =
  let (_ : Source_map.info * _) =
    full
      ~shapes
      ~standalone
      ~wrap_with_fun
      ~profile
      ~link
      ~named_value_lookups_known:false
      ~source_map:false
      ~formatter
      p
  in
  ()

let f
    ?(standalone = true)
    ?(wrap_with_fun = `Iife)
    ?(profile = Profile.O1)
    ?(shapes = false)
    ?(named_value_lookups_known = false)
    ~link
    ~source_map
    ~formatter
    p =
  full
    ~standalone
    ~wrap_with_fun
    ~shapes
    ~profile
    ~link
    ~named_value_lookups_known
    ~source_map
    ~formatter
    p

let f'
    ?(standalone = true)
    ?(wrap_with_fun = `Iife)
    ?(profile = Profile.O1)
    ~link
    formatter
    p =
  full_no_source_map ~formatter ~shapes:false ~standalone ~wrap_with_fun ~profile ~link p

let from_string ~prims ~debug s formatter =
  let p = Parse_bytecode.from_string ~prims ~debug s in
  full_no_source_map
    ~formatter
    ~shapes:false
    ~standalone:false
    ~wrap_with_fun:`Anonymous
    ~profile:O1
    ~link:`No
    p
