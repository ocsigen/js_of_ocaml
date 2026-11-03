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

open! Stdlib
open Code

let debug = Debug.find "call-graph"

let times = Debug.find "times"

let block_deps ~info ~non_escaping ~ambiguous block =
  List.iter block.body ~f:(fun i ->
      match i with
      | Let (_, Apply { f; exact; _ }) -> (
          match Global_flow.get_approx info f with
          | Top -> ()
          | Values { known; others } ->
              if (not exact) || others || Var.Set.compare_cardinal_with known 1 > 0
              then
                Var.Set.iter
                  (fun x ->
                    Var.Hashtbl.replace ambiguous x ();
                    (* Double translation: the CPS version may be called as well *)
                    Option.iter
                      ~f:(fun c -> Var.Hashtbl.replace ambiguous c ())
                      (Var.Hashtbl.find_opt info.Global_flow.info_cps_versions x))
                  known;
              if debug ()
              then
                Format.eprintf "CALL others:%b known:%d@." others (Var.Set.cardinal known)
          )
      | Let (x, Closure _) -> (
          match Global_flow.get_approx info x with
          | Top -> ()
          | Values { known; others } ->
              if
                Var.Set.compare_cardinal_with known 1 = 0
                && (not others)
                && Var.Set.mem x known
              then (
                let may_escape = Var.ISet.mem info.Global_flow.info_may_escape x in
                if debug () then Format.eprintf "CLOSURE may-escape:%b@." may_escape;
                if not may_escape then Var.Hashtbl.replace non_escaping x ()))
      | Let (_, (Prim _ | Block _ | Constant _ | Field _ | Special _))
      | Event _ | Assign _ | Set_field _ | Offset_ref _ | Array_set _ -> ())

type t =
  { unambiguous_non_escaping : unit Var.Hashtbl.t
  ; flow_info : Global_flow.info
  ; backend_wrappable : Var.t -> bool
  ; unknown_tail_calls : unit Var.Hashtbl.t Lazy.t
  ; directly_called : unit Var.Hashtbl.t Lazy.t
  }

let direct_calls_only info f =
  Config.Flag.optcall () && Var.Hashtbl.mem info.unambiguous_non_escaping f

(* Only closures can be called directly *)
let wrappable info f =
  info.backend_wrappable f
  && (not (direct_calls_only info f))
  && Var.idx f < Array.length info.flow_info.Global_flow.info_defs
  &&
  match info.flow_info.Global_flow.info_defs.(Var.idx f) with
  | Expr (Closure _) -> true
  | Expr _ | Phi _ -> false

let has_unknown_tail_calls info f = Var.Hashtbl.mem (Lazy.force info.unknown_tail_calls) f

let has_direct_calls info f = Var.Hashtbl.mem (Lazy.force info.directly_called) f

(* The functions called directly somewhere: the function called at an
   exact call site is statically known (see [Generate]) *)
let directly_called_functions p info =
  let h = Var.Hashtbl.create 128 in
  fold_closures
    p
    (fun _ _ (pc, _) _ () ->
      traverse
        { fold = Code.fold_children }
        (fun pc () ->
          List.iter (Addr.Map.find pc p.blocks).body ~f:(fun i ->
              match i with
              | Let (x, Apply { f; exact = true; _ }) -> (
                  match Global_flow.get_unique_closure info ~call:x f with
                  | Some (g, _, false) -> Var.Hashtbl.replace h g ()
                  | Some (_, _, true) | None -> ())
              | _ -> ()))
        pc
        p.blocks
        ())
    ();
  h

(* The function called at a call site, when it is known and either
   only called directly, or [wrappable]: then, the call site is a
   direct call, while other uses of the function go through a wrapper.
   A function only called directly is never one of several possible
   callees: such call sites are ambiguous (see [block_deps]). As in
   [Global_flow.get_unique_closure], blocks are ignored, since they
   cannot be called. *)
let known_callee info call_info ~wrappable exact f =
  match Global_flow.get_approx info f with
  | Top -> None
  | Values { known; others } ->
      if exact && not others
      then
        let closures =
          Var.Set.filter
            (fun g ->
              match info.Global_flow.info_defs.(Var.idx g) with
              | Expr (Closure _) -> true
              | Expr _ | Phi _ -> false)
            known
        in
        if Var.Set.compare_cardinal_with closures 1 = 0
        then
          let g = Var.Set.choose closures in
          if direct_calls_only call_info g || wrappable g then Some g else None
        else None
      else None

let propagate nodes edges eligible =
  let rec propagate n =
    List.iter
      ~f:(fun n' ->
        if (not (Var.Hashtbl.mem nodes n')) && eligible n'
        then (
          Var.Hashtbl.add nodes n' ();
          propagate n'))
      (Var.Hashtbl.find_all edges n)
  in
  (* [nodes] is extended during the propagation: iterate over a copy *)
  List.iter ~f:propagate (Var.Hashtbl.fold (fun n () l -> n :: l) nodes [])

(* The functions containing a tail call that is not known to be a
   direct call, and the functions that (transitively) tail call them,
   among [eligible] functions *)
let unknown_tail_calls p info call_info ~wrappable eligible =
  let has_tail_calls = Var.Hashtbl.create 16 in
  let tail_callers = Var.Hashtbl.create 16 in
  let find_tail_calls f pc =
    Code.traverse
      { fold = Code.fold_children }
      (fun pc () ->
        let block = Addr.Map.find pc p.blocks in
        match block.branch with
        | Return x -> (
            match last_instr block.body with
            | Some (Let (x', Apply { f = g; exact; _ })) when Code.Var.equal x x' -> (
                match known_callee info call_info ~wrappable exact g with
                | None -> Var.Hashtbl.replace has_tail_calls f ()
                | Some g -> Var.Hashtbl.add tail_callers g f)
            | _ -> ())
        | _ -> ())
      pc
      p.blocks
      ()
  in
  fold_closures
    p
    (fun name_opt _ (pc, _) _ () ->
      Option.iter ~f:(fun f -> find_tail_calls f pc) name_opt)
    ();
  propagate has_tail_calls tail_callers eligible;
  has_tail_calls

let call_graph
    ?(on_call = fun _ _ _ ~f:_ _ ~in_handler:_ -> ())
    p
    info
    call_info
    ~wrappable =
  let under_handler = Var.Hashtbl.create 16 in
  let callees = Var.Hashtbl.create 16 in
  let callers = Var.Hashtbl.create 16 in
  let visit name_opt pc traps =
    let block = Addr.Map.find pc p.blocks in
    List.iter block.body ~f:(fun i ->
        match i with
        | Let (x, Apply { f; exact; _ }) -> (
            match known_callee info call_info ~wrappable exact f with
            | None -> ()
            | Some g -> (
                on_call name_opt pc x ~f g ~in_handler:(not (List.is_empty traps));
                match traps with
                | _ :: _ -> Var.Hashtbl.replace under_handler g ()
                | [] ->
                    Option.iter
                      ~f:(fun f ->
                        Var.Hashtbl.add callees f g;
                        Var.Hashtbl.add callers g f)
                      name_opt))
        | Let (_, (Closure _ | Prim _ | Block _ | Constant _ | Field _ | Special _))
        | Event _ | Assign _ | Set_field _ | Offset_ref _ | Array_set _ -> ())
  in
  fold_closures
    p
    (fun name_opt _ (pc, _) _ () -> Code.iter_trap_scopes p.blocks pc ~f:(visit name_opt))
    ();
  under_handler, callers, callees

(* Raising functions return null instead of throwing an exception.
   A tail call from a non-raising function to a raising function is
   thus not a tail call anymore, since the null value needs to be
   turned into an exception. This only adds a bounded overhead, as
   such a call is never part of a cycle of tail calls: along a cycle,
   all functions have the same return type (hence are all eligible or
   not), [has_tail_calls] is propagated to all functions (through
   [tail_callers]), [under_handler] as well (through [callees]) if no
   function has unknown tail calls, and finally the raising property
   (through [callers]).

   A raising function which can also be called through a closure is
   wrapped: the wrapper converts the null value into an exception, so
   the call from the wrapper to the function is not a tail call
   either. But a cycle of tail calls going through the wrapper
   contains an unknown tail call, so [has_tail_calls] is propagated to
   all functions of the cycle, which are thus not raising.

   Without tail calls ([tail_calls] is false), none of this matters:
   a call to a raising function is never a tail call to begin with. *)
let raising_functions ?cold ?on_call p info call_info ~tail_calls eligible =
  let wrappable f = wrappable call_info f in
  let under_handler, callers, callees = call_graph ?on_call p info call_info ~wrappable in
  let has_tail_calls =
    if tail_calls
    then unknown_tail_calls p info call_info ~wrappable eligible
    else Var.Hashtbl.create 1
  in
  propagate under_handler callees (fun f ->
      eligible f && not (Var.Hashtbl.mem has_tail_calls f));
  let h = Var.Hashtbl.create 16 in
  let eligible f =
    eligible f
    && Var.Hashtbl.mem under_handler f
    && not (Var.Hashtbl.mem has_tail_calls f)
  in
  Code.fold_closures
    p
    (fun name_opt _params (pc, _) _ () ->
      match name_opt with
      | None -> ()
      | Some name ->
          if
            (direct_calls_only call_info name || wrappable name)
            && eligible name
            && Code.raises_outside_handlers ?cold p.blocks pc
          then Var.Hashtbl.add h name ())
    ();
  propagate h callers eligible;
  if debug () then Format.eprintf " raising functions:%d@." (Var.Hashtbl.length h);
  h

let f ~wrappable:backend_wrappable p info =
  let t = Timer.make () in
  let non_escaping = Var.Hashtbl.create 128 in
  let ambiguous = Var.Hashtbl.create 128 in
  Addr.Map.iter (fun _ block -> block_deps ~info ~non_escaping ~ambiguous block) p.blocks;
  if debug ()
  then Format.eprintf "SUMMARY non-escaping:%d" (Var.Hashtbl.length non_escaping);
  Var.Hashtbl.iter (fun x () -> Var.Hashtbl.remove non_escaping x) ambiguous;
  (* Double translation: both versions of a function share their closure,
     which holds the code pointers of both versions or none of them. This
     holds since the CPS version is only reachable through the direct-style
     one: it is ambiguous (see above) or escapes (see [Global_flow]) when
     the direct-style version does. *)
  Var.Hashtbl.iter
    (fun d c ->
      assert (Bool.equal (Var.Hashtbl.mem non_escaping d) (Var.Hashtbl.mem non_escaping c)))
    info.Global_flow.info_cps_versions;
  if debug ()
  then Format.eprintf " unambiguous-non-escaping:%d@." (Var.Hashtbl.length non_escaping);
  if times () then Format.eprintf "  call graph analysis: %a@." Timer.print t;
  let rec call_info =
    { unambiguous_non_escaping = non_escaping
    ; flow_info = info
    ; backend_wrappable
    ; unknown_tail_calls =
        (* Functions whose return value cannot be unboxed by a wrapper:
           the call from the wrapper to the function would not be a
           tail call *)
        lazy
          (unknown_tail_calls p info call_info ~wrappable:(wrappable call_info) (fun _ ->
               true))
    ; directly_called = lazy (directly_called_functions p info)
    }
  in
  call_info
