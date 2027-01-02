(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2013 Hugo Heuzard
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

(****)

let oxcaml = true [@@if oxcaml]

let oxcaml = false [@@if not oxcaml]

let introspect = true [@@if introspect]

let introspect = false [@@if not introspect]

module Flag = struct
  let optims = ref []

  let available () = List.map ~f:fst !optims

  let o ~name ~default =
    let state =
      match List.string_assoc name !optims with
      | Some x -> x
      | None ->
          let state = ref default in
          optims := (name, state) :: !optims;
          state
    in
    fun () -> !state

  let find s =
    match List.string_assoc s !optims with
    | Some x -> !x
    | None -> failwith (Printf.sprintf "The option named %S doesn't exist" s)

  let set s b =
    match List.string_assoc s !optims with
    | Some s -> s := b
    | None -> failwith (Printf.sprintf "The option named %S doesn't exist" s)

  let disable s =
    match List.string_assoc s !optims with
    | Some s -> s := false
    | None -> failwith (Printf.sprintf "The option named %S doesn't exist" s)

  let enable s =
    match List.string_assoc s !optims with
    | Some s -> s := true
    | None -> failwith (Printf.sprintf "The option named %S doesn't exist" s)

  let pretty = o ~name:"pretty" ~default:false

  let stable_var = o ~name:"stable_var" ~default:false

  let debuginfo = o ~name:"debuginfo" ~default:false

  let deadcode = o ~name:"deadcode" ~default:true

  let globaldeadcode = o ~name:"globaldeadcode" ~default:true

  let shortvar = o ~name:"shortvar" ~default:true

  let compact = o ~name:"compact" ~default:true

  let optcall = o ~name:"optcall" ~default:true

  let inline = o ~name:"inline" ~default:true

  let lcm = o ~name:"lcm" ~default:true

  let clone_higher_order = o ~name:"clone-higher-order" ~default:true

  let int_range = o ~name:"int-range" ~default:true

  let effects = o ~name:"effects" ~default:false

  let oxcaml_use_unyielding_debuginfo_for_effect_cps =
    o ~name:"oxcaml-use-unyielding-debuginfo-for-effect-cps" ~default:true

  let staticeval = o ~name:"staticeval" ~default:true

  let cond_propagation = o ~name:"cond-propagation" ~default:true

  let share_constant = o ~name:"share" ~default:true

  let strictmode = o ~name:"strict" ~default:true

  let debugger = o ~name:"debugger" ~default:true

  let genprim = o ~name:"genprim" ~default:true

  let excwrap = o ~name:"excwrap" ~default:true

  let exn_sentinel = o ~name:"exn-sentinel" ~default:true

  let improved_stacktrace = o ~name:"with-js-error" ~default:false

  let inline_callgen = o ~name:"callgen" ~default:false

  let safe_string = o ~name:"safestring" ~default:true

  let introspection = o ~name:"introspection" ~default:introspect

  let use_js_string = o ~name:"use-js-string" ~default:true

  let check_magic = o ~name:"check-magic-number" ~default:true

  let compact_vardecl = o ~name:"vardecl" ~default:false

  let constant_sinking = o ~name:"constant-sinking" ~default:true

  let var_coalescing = o ~name:"var-coalescing" ~default:true

  let wasm_var_coalescing = o ~name:"wasm-var-coalescing" ~default:true

  let wasm_local_sink = o ~name:"wasm-local-sink" ~default:true

  let wasm_cast_reuse = o ~name:"wasm-cast-reuse" ~default:true

  let header = o ~name:"header" ~default:true

  let auto_link = o ~name:"auto-link" ~default:true

  let es6 = o ~name:"es6" ~default:false

  let load_shapes_auto = o ~name:"load-shapes-auto" ~default:false

  let toplevel = o ~name:"toplevel" ~default:false

  let wasi = o ~name:"wasi" ~default:false

  let split_toplevel = o ~name:"split-toplevel" ~default:true
end

module Param = struct
  let int default =
    ( default
    , int_of_string
    , fun s ->
        try
          ignore (int_of_string s : int);
          Ok ()
        with _ -> Error "expecting an integer" )

  let enum : (string * 'a) list -> _ = function
    | (_, v) :: _ as l ->
        ( v
        , (fun x ->
            match List.string_assoc x l with
            | Some x -> x
            | None -> assert false)
        , fun x ->
            if List.exists ~f:(fun (y, _) -> String.equal x y) l
            then Ok ()
            else
              Error
                (Printf.sprintf
                   "expecting one of %s"
                   (String.concat ~sep:", " (List.map l ~f:fst))) )
    | _ -> assert false

  let params : (string * _) list ref = ref []

  let p ~name ~desc (default, convert, valid) =
    assert (Option.is_none (List.string_assoc name !params));
    let state = ref default in
    let set : string -> unit =
     fun v ->
      try state := convert v
      with _ -> failwith (Printf.sprintf "malformed option %s=%s." name v)
    in
    params := (name, (set, desc, valid)) :: !params;
    fun () -> !state

  let set s v =
    match List.string_assoc s !params with
    | Some (f, _, _) -> f v
    | None -> failwith (Printf.sprintf "The option named %S doesn't exist" s)

  let all () = List.map !params ~f:(fun (n, (_, d, valid)) -> n, d, valid)

  (* Large switches are split into a binary tree of smaller switches.
     Current engines compile dense switches to jump tables, so splitting
     does not help, except on QuickJS, which tests the cases one after the
     other (see compiler/perf-notes/switch/README.md). *)
  let switch_max_case =
    p ~name:"switch_size" ~desc:"set the maximum number of case in a switch" (int 256)

  let inlining_limit =
    p ~name:"inlining-limit" ~desc:"set the size limit for inlining" (int 150)

  let functor_inlining_limit =
    p
      ~name:"functor-inlining-limit"
      ~desc:"set the size limit for inlining functor-like functions"
      (int 2000)

  let tailcall_max_depth =
    p
      ~name:"tc_depth"
      ~desc:"set the maximum number of recursive tailcalls defore returning a trampoline"
      (int 50)

  let constant_list_max_length =
    (* This parameter was named [cst_depth], and was also bounding the
       nesting depth of constants, which is now bounded by [expr_depth]
       below. *)
    p
      ~name:"cst_list_size"
      ~desc:
        "set the length above which a constant list is built from a flat JavaScript array"
      (int 10)

  let expression_max_depth =
    p
      ~name:"expr_depth"
      ~desc:
        "set the approximate maximum nesting depth of the generated JavaScript \
         expressions: past it, a subexpression is bound to a variable (deeply nested \
         expressions overflow the stack of JavaScript parsers)"
      (int 100)

  let labelled_block_max_depth =
    (* Above this many sibling merge-node branch targets, emit a flat
       selector-driven dispatch loop instead of a tower of nested labelled
       blocks, to bound the statement-nesting depth of generated functions
       (deep nesting overflows some JS engine parsers, e.g. SpiderMonkey). *)
    p
      ~name:"label_depth"
      ~desc:
        "set the maximum number of nested labelled blocks before switching to a flat \
         dispatch loop"
      (int 10)

  let break_sinking_max_depth =
    (* Each break sunk out of a labelled block nests what follows it one
       level deeper, so this bounds the nesting depth introduced by sinking
       (deep nesting overflows some JS engine parsers). Setting it to 0
       disables break sinking. *)
    p
      ~name:"break_sink_depth"
      ~desc:
        "set the maximum number of breaks sunk out of a labelled block, each adding one \
         level of nesting (0 disables break sinking)"
      (int 10)

  let toplevel_split_size =
    p
      ~name:"toplevel_split_size"
      ~desc:
        "set the size (in AST nodes) above which a piece of the Wasm toplevel function \
         is outlined into a separate function"
      (int 10000)

  type tc =
    | TcNone
    | TcTrampoline

  let tc_equal (a : tc) b = Poly.equal a b

  (* | TcWhile *)

  let tc_default = TcTrampoline

  let _tc_all =
    tc_default
    :: List.filter [ TcNone; TcTrampoline ] ~f:(fun x -> not (tc_equal tc_default x))

  let tailcall_optim =
    p
      ~name:"tc"
      ~desc:"Set tailcall optimisation"
      (enum [ "trampoline", TcTrampoline (* default *); "none", TcNone ])

  let clone_higher_order_budget =
    p
      ~name:"clone-budget"
      ~desc:
        "set the maximal number of instructions added by cloning a higher-order function \
         for the functions it is passed"
      (int 300)

  let lambda_lifting_threshold =
    (* When we reach this depth, we start looking for functions to be lifted *)
    p
      ~name:"lifting-threshold"
      ~desc:"Set threshold for lifting deeply nested functions"
      (int 50)

  let lambda_lifting_baseline =
    (* Level at which functions are lifted *)
    p
      ~name:"lifting-baseline"
      ~desc:"Set baseline for lifting deeply nested functions"
      (int 1)
end

(****)

let target_ : [ `JavaScript | `Wasm | `None ] ref = ref `None

let target () =
  match !target_ with
  | `None -> failwith "target was not set"
  | (`JavaScript | `Wasm) as t -> t

let set_target (t : [ `JavaScript | `Wasm ]) =
  (match t with
  | `JavaScript -> Targetint.set_num_bits 32
  | `Wasm -> Targetint.set_num_bits 31);
  target_ := (t :> [ `JavaScript | `Wasm | `None ])

type effects_backend =
  [ `Disabled
  | `Cps
  | `Double_translation
  | `Jspi
  | `Native
  ]

let effects_ : [< `None | effects_backend ] ref = ref `None

let effects () =
  match !effects_ with
  | `None -> failwith "effects was not set"
  | (`Jspi | `Cps | `Native | `Disabled | `Double_translation) as b -> b

let set_effects_backend (backend : effects_backend) =
  effects_ := (backend :> [ `None | effects_backend ])

let target_env_ = ref Target_env.Isomorphic

let target_env () = !target_env_

let set_target_env env = target_env_ := env
