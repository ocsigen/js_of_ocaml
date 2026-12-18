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

(* We compute which functions and which call points needs to be in CPS. *)

open! Stdlib

let times = Debug.find "times"

let double_translate () =
  match Config.effects () with
  | `Disabled | `Jspi | `Native -> assert false
  | `Cps -> false
  | `Double_translation -> true

(* We turn mutually recursive functions into CPS so that calls between
   them are tail calls. This is not needed when targeting Wasm, which
   has proper tail calls, nor with double translation, where
   [Generate_closure] trampolines the tail calls between the direct-style
   versions of these functions, which CPS call points can fall back to. *)
let cps_for_tail_calls () =
  match Config.target () with
  | `JavaScript -> not (double_translate ())
  | `Wasm -> false

(* Whether we compute the groups of mutually recursive functions. When
   targeting JavaScript, the functions of such a group must all be in
   CPS, or none of them: either they are all turned into CPS (see
   [cps_for_tail_calls]), or, with double translation, the trampoline
   used for their direct-style versions (see [Generate_closure])
   expects a group to be transformed consistently (see
   [link_recursive_groups]). *)
let track_recursive_groups () =
  match Config.target () with
  | `JavaScript -> true
  | `Wasm -> false

open Code

let add_var = Var.ISet.add

(* x depends on y *)
let add_dep deps x y =
  let idx = Var.idx y in
  deps.(idx) <- Var.Set.add x deps.(idx)

let add_tail_dep deps x y =
  if not (Var.Map.mem x !deps) then deps := Var.Map.add x Var.Set.empty !deps;
  deps :=
    Var.Map.update
      y
      (fun s -> Some (Var.Set.add x (Option.value ~default:Var.Set.empty s)))
      !deps

let rec block_iter_last ~f l =
  match l with
  | [] -> ()
  | [ i ] -> f true i
  | [ i; Event _ ] -> f true i
  | i :: l ->
      f false i;
      block_iter_last ~f l

let block_deps ~info ~vars ~tail_deps ~deps ~blocks ~fun_name pc =
  let block = Addr.Map.find pc blocks in
  block_iter_last block.body ~f:(fun is_last i ->
      match i with
      | Let (x, Apply { f; yielding; _ }) -> (
          add_var vars x;
          (match fun_name with
          | None -> ()
          | Some g -> (
              add_var vars g;
              (* If a call point is in CPS, then the englobing function
                 should be in CPS. Exception: without double translation,
                 a call proven unyielding by the OCaml compiler can remain
                 in a direct-style function even if its callees are in
                 CPS: it then runs the callee to completion (see
                 [Effects.bridge_calls]). This is only done when all the
                 callees are known: calls to unknown functions are
                 typically calls to the argument of a higher-order function
                 such as [List.iter], performed repeatedly; running the
                 callee to completion each time would be costly, so the
                 higher-order function remains in CPS, and its callers
                 bridge a single call to it. With double translation, the
                 direct-style version of the callee is used instead, and
                 the call point is never in CPS (see [is_unyielding_call]). *)
              match yielding, Var.Tbl.get info.Global_flow.info_approximation f with
              | Unyielding, Values { others = false; _ } when not (double_translate ()) ->
                  ()
              | (Unyielding | May_yield | Unknown), (Top | Values _) -> add_dep deps g x));
          match Var.Tbl.get info.Global_flow.info_approximation f with
          | Top -> ()
          | Values { known; others } ->
              let known_tail_call =
                track_recursive_groups ()
                && (not others)
                && is_last
                &&
                match block.branch with
                | Return x' -> Var.equal x x'
                | _ -> false
              in
              Var.Set.iter
                (fun g ->
                  add_var vars g;
                  (if known_tail_call
                   then
                     match fun_name with
                     | None -> ()
                     | Some f -> add_tail_dep tail_deps f g);
                  (* If a called function is in CPS, then the call
                     point is in CPS *)
                  add_dep deps x g;
                  (* Conversally, if a call point is in CPS then all
                     called functions must be in CPS *)
                  if not (double_translate ()) then add_dep deps g x)
                known)
      | Let
          ( x
          , Prim
              ( Extern
                  ( ( "%perform"
                    | "%reperform"
                    | "%resume"
                    | "%continue"
                    | "%discontinue"
                    | "%discontinue_with_backtrace"
                    | "%with_stack"
                    | "%with_stack_preemptible" )
                  , _ )
              , _ ) ) -> (
          add_var vars x;
          match fun_name with
          | None -> ()
          | Some f ->
              add_var vars f;
              (* If a function contains effect primitives, it must be
                 in CPS *)
              add_dep deps f x)
      | Let (x, Closure _) -> add_var vars x
      | Let (_, (Prim _ | Block _ | Constant _ | Field _ | Special _))
      | Event _ | Assign _ | Set_field _ | Offset_ref _ | Array_set _ -> ())

let program_deps ~info ~vars ~tail_deps ~deps p =
  fold_closures
    p
    (fun fun_name _ (pc, _) _ () ->
      traverse
        { fold = Code.fold_children }
        (fun pc () ->
          block_deps ~info ~vars ~tail_deps ~deps ~blocks:p.blocks ~fun_name pc)
        pc
        p.blocks
        ())
    ()

module Domain = struct
  type t = bool

  let equal = Bool.equal

  let bot = false
end

module G = Dgraph.Make_Imperative (Var) (Var.ISet) (Var.Tbl)
module Solver = G.Solver (Domain)

let fold_children g f x acc =
  let acc = ref acc in
  g.G.iter_children (fun y -> acc := f y !acc) x;
  !acc

(* Whether [x] is a call point that the OCaml compiler proved unable to perform
   an effect. Such a call never needs to be in CPS: even in CPS context, we can
   call the direct-style version of the callee, no matter which function ends
   up being called. This holds for calls between mutually recursive functions
   as well: the consistency of recursive groups is ensured separately (see
   [link_recursive_groups]). *)
let is_unyielding_call ~info x =
  double_translate ()
  &&
  match info.Global_flow.info_defs.(Var.idx x) with
  | Expr (Apply { yielding = Unyielding; _ }) -> true
  | Expr (Apply { yielding = Unknown; _ }) ->
      (* This analysis should never see [Unknown]; only passes afterwards should ever emit
         it *)
      assert false
  | Expr
      ( Apply { yielding = May_yield; _ }
      | Closure _ | Prim _ | Block _ | Constant _ | Field _ | Special _ )
  | Phi _ -> false

(* Whether [x] may run below an effect handler, that is, whether its
   stack frame may be captured by a continuation. A function may run
   below an effect handler if it escapes (fiber bodies and effect
   handlers are passed to the [%with_stack] and [%resume] primitives,
   so they escape), or if it is called from a call point that may
   itself run below an effect handler. A call point may run below an
   effect handler if the function containing it may, except when the
   OCaml compiler has proven the call unyielding: the callee then runs
   in direct style whatever the context (see [is_unyielding_call]).
   Toplevel code never runs below an effect handler.

   A function that never runs below an effect handler does not need a
   CPS version. This is only used with double translation, where a
   direct-style version of every function is available, so that a CPS
   call point can always fall back to calling the direct-style version
   of a callee that has no CPS version.

   The dependencies are the same as for [cps_needed], but the
   information flows in the opposite direction: from callers to
   callees. So this is solved on the reversed graph, reading [deps]. *)
let below_handler ~info ~deps st x =
  let from_callers () =
    fold_children deps (fun y acc -> acc || Var.Tbl.get st y) x false
  in
  match info.Global_flow.info_defs.(Var.idx x) with
  | Expr (Closure _) -> Var.ISet.mem info.Global_flow.info_may_escape x || from_callers ()
  | Expr (Apply _) -> (not (is_unyielding_call ~info x)) && from_callers ()
  | Expr (Prim _ | Block _ | Constant _ | Field _ | Special _) | Phi _ -> from_callers ()

let cps_needed ~info ~in_mutual_recursion ~rev_deps ~below st x =
  (match below with
    | None -> true
    | Some below -> Var.Tbl.get below x)
  &&
  (* Mutually recursive functions are turned into CPS for tail
     optimization (see [cps_for_tail_calls]) *)
  (Var.Set.mem x in_mutual_recursion
  || (not (is_unyielding_call ~info x))
     &&
     let idx = Var.idx x in
     fold_children rev_deps (fun y acc -> acc || Var.Tbl.get st y) x false
     ||
     match info.Global_flow.info_defs.(idx) with
     | Expr (Apply { f; args; exact; _ }) -> (
         (* If we don't know all possible functions at a call point, it
         must be in CPS *)
         match Var.Tbl.get info.Global_flow.info_approximation f with
         | Top -> true
         | Values { known; others } ->
             others
             || (not exact)
                &&
                (* Likewise if a function may be applied to too many
                   arguments: the closure it returns is then applied
                   to the remaining arguments *)
                let nargs = List.length args in
                Var.Set.exists
                  (fun g ->
                    match info.Global_flow.info_defs.(Var.idx g) with
                    | Expr (Closure (params, _, _)) -> List.length params < nargs
                    | _ -> true)
                  known)
     | Expr (Closure _) ->
         (not (double_translate ()))
         &&
         (* If a function escapes, it must be in CPS *)
         Var.ISet.mem info.Global_flow.info_may_escape x
     | Expr
         (Prim
            ( Extern
                ( ( "%perform"
                  | "%reperform"
                  | "%resume"
                  | "%continue"
                  | "%discontinue"
                  | "%discontinue_with_backtrace"
                  | "%with_stack"
                  | "%with_stack_preemptible" )
                , _ )
            , _ )) ->
         (* Effects primitives are in CPS *)
         true
     | Expr (Prim _ | Block _ | Constant _ | Field _ | Special _) | Phi _ -> false)

module SCC = Strongly_connected_components.Make (Var)

(* The groups of mutually recursive functions *)
let find_mutually_recursive_calls tail_deps =
  let scc = SCC.component_graph !tail_deps in
  Array.fold_left
    ~f:(fun groups (c, _) ->
      match c with
      | SCC.No_loop _ -> groups
      | Has_loop l -> l :: groups)
    ~init:[]
    scc

(* With double translation, the trampoline used for the direct-style
   versions of a group of mutually recursive functions (see
   [Generate_closure]) expects either all of them or none of them to have
   a CPS version. We link the functions of each group in a cycle of
   dependencies: a function is then in CPS whenever another function of
   its group is, and may run below an effect handler whenever another
   function of its group may. *)
let link_recursive_groups ~deps groups =
  List.iter groups ~f:(fun l ->
      match l with
      | [] -> ()
      | first :: _ ->
          let rec link l =
            match l with
            | [] -> ()
            | [ x ] -> add_dep deps x first
            | x :: (y :: _ as rem) ->
                add_dep deps x y;
                link rem
          in
          link l)

let annot st xi =
  match (xi : Print.xinstr) with
  | Instr (Let (x, _)) when Var.Set.mem x st -> "*"
  | _ -> " "

let f p info =
  let t = Timer.make () in
  let t1 = Timer.make () in
  let nv = Var.count () in
  let vars = Var.ISet.empty () in
  let deps = Array.make nv Var.Set.empty in
  let tail_deps = ref Var.Map.empty in
  program_deps ~info ~vars ~tail_deps ~deps p;
  if times () then Format.eprintf "      fun analysis (initialize): %a@." Timer.print t1;
  let t2 = Timer.make () in
  let groups =
    if track_recursive_groups () then find_mutually_recursive_calls tail_deps else []
  in
  let in_mutual_recursion =
    if cps_for_tail_calls ()
    then
      List.fold_left
        groups
        ~f:(fun s l -> List.fold_left l ~f:(fun s x -> Var.Set.add x s) ~init:s)
        ~init:Var.Set.empty
    else Var.Set.empty
  in
  if double_translate () then link_recursive_groups ~deps groups;
  if times () then Format.eprintf "      fun analysis (tail calls): %a@." Timer.print t2;
  let t3 = Timer.make () in
  let g =
    { G.domain = vars; iter_children = (fun f x -> Var.Set.iter f deps.(Var.idx x)) }
  in
  let rev_deps = G.invert () g in
  let below =
    if double_translate ()
    then Some (Solver.f () rev_deps (below_handler ~info ~deps:g))
    else None
  in
  let res = Solver.f () g (cps_needed ~info ~in_mutual_recursion ~rev_deps ~below) in
  if times () then Format.eprintf "      fun analysis (solve): %a@." Timer.print t3;
  let s = ref Var.Set.empty in
  Var.Tbl.iter (fun x v -> if v then s := Var.Set.add x !s) res;
  if times () then Format.eprintf "    fun analysis: %a@." Timer.print t;
  !s
