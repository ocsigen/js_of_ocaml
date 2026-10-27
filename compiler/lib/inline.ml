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
open Code

let debug = Debug.find "inlining"

let times = Debug.find "times"

let stats = Debug.find "stats"

let debug_stats = Debug.find "stats-debug"

(****)

(*
We try to find a good order to traverse the code:
- when a function calls another function or contains another function,
  we process it after the other function
- in case of recursive cycles, we process functions called only once
  first
*)

let collect_closures p =
  let closures = Var.Hashtbl.create 128 in
  let rec traverse p enclosing pc =
    Code.traverse
      { fold = Code.fold_children }
      (fun pc () ->
        let block = Addr.Map.find pc p.blocks in
        List.iter
          ~f:(fun i ->
            match i with
            | Let (f, Closure (params, ((pc', _) as cont), (hint, _))) ->
                Var.Hashtbl.add closures f (params, cont, enclosing, hint);
                traverse p (Some f) pc'
            | _ -> ())
          block.body)
      pc
      p.blocks
      ()
  in
  traverse p None p.start;
  closures

let collect_deps p closures =
  let deps = Var.Hashtbl.create (Var.Hashtbl.length closures) in
  Var.Hashtbl.iter (fun f _ -> Var.Hashtbl.add deps f (ref Var.Set.empty)) closures;
  let traverse p g pc =
    let add_dep f =
      if Var.Hashtbl.mem closures f
      then
        let s = Var.Hashtbl.find deps f in
        s := Var.Set.add g !s
    in
    Code.traverse
      { fold = Code.fold_children }
      (fun pc () ->
        let block = Addr.Map.find pc p.blocks in
        Freevars.iter_block_free_vars add_dep block;
        List.iter
          ~f:(fun i ->
            match i with
            | Let (f, Closure _) -> add_dep f
            | _ -> ())
          block.body)
      pc
      p.blocks
      ()
  in
  Var.Hashtbl.iter (fun f (_, (pc, _), _, _) -> traverse p f pc) closures;
  Var.Hashtbl.fold (fun f s m -> Var.Map.add f !s m) deps Var.Map.empty

module Var_SCC = Strongly_connected_components.Make (Var)

let visit_closures p ~live_vars f acc =
  let closures = collect_closures p in
  let deps = collect_deps p closures in
  let f' ~recursive acc g =
    let params, cont, enclosing_function, closure_hint = Var.Hashtbl.find closures g in
    f
      ~recursive
      ~enclosing_function
      ~current_function:(Some g)
      ~closure_hint
      ~params
      ~cont
      acc
  in
  let rec visit ~recursive deps acc =
    let scc = Var_SCC.connected_components_sorted_from_roots_to_leaf deps in
    Array.fold_left
      scc
      ~f:(fun acc group ->
        match group with
        | Var_SCC.No_loop g -> f' ~recursive acc g
        | Has_loop l ->
            let set = Var.Set.of_list l in
            let deps' =
              List.fold_left
                ~f:(fun deps' g ->
                  Var.Map.add
                    g
                    (Var.Set.inter
                       (if recursive || live_vars.(Var.idx g) > 1
                        then
                          (* Make sure that inner closures are
                             processed before their enclosing
                             closure *)
                          let _, _, enclosing, _ = Var.Hashtbl.find closures g in
                          match enclosing with
                          | None -> Var.Set.empty
                          | Some enclosing -> Var.Set.singleton enclosing
                        else Var.Map.find g deps)
                       set)
                    deps')
                ~init:Var.Map.empty
                l
            in
            visit ~recursive:true deps' acc)
      ~init:acc
  in
  let acc = visit ~recursive:false deps acc in
  f
    ~recursive:false
    ~enclosing_function:None
    ~current_function:None
    ~closure_hint:None
    ~params:[]
    ~cont:(p.start, [])
    acc

(****)

module SCC = Strongly_connected_components.Make (Addr)

let blocks_in_loop p pc =
  let g =
    Code.traverse
      { fold = Code.fold_children }
      (fun pc g ->
        Addr.Map.add pc (Code.fold_children p.blocks pc Addr.Set.add Addr.Set.empty) g)
      pc
      p.blocks
      Addr.Map.empty
  in
  let scc = SCC.component_graph g in
  Array.fold_left
    ~f:(fun s (c, _) ->
      match c with
      | SCC.No_loop _ -> s
      | Has_loop l -> List.fold_left ~f:(fun s x -> Addr.Set.add x s) l ~init:s)
    ~init:Addr.Set.empty
    scc

(****)

type 'a cache = 'a option ref

(* Information about a function candidate for inlining. Some
   information / statistics about this function are computed lazily
   and stored there. *)

type info =
  { f : Var.t
  ; params : Var.t list
  ; cont : Code.cont
  ; closure_hint : Optimization_hint.closure_hint option
  ; enclosing_function : Var.t option
  ; recursive : bool
  ; loops : bool cache
  ; body_size : int cache
  ; full_size : int cache
  ; closure_count : int cache
  ; init_code : int cache
  ; returns_a_block : bool cache
  ; open_recursion : bool cache
  ; interesting_params : (Var.t * int) list cache
  ; ref_params : Var.t list cache
  ; guard : bool cache
  }

type local_ref =
  { ref_function : Var.t option  (** The function allocating the reference *)
  ; mutable only_accessed : bool
        (** Whether the reference is only read, updated, or passed to
            functions, in this function *)
  ; mutable passed_to : (Var.t * int) list
        (** The functions it is passed to, and at which position *)
  }

type known_value =
  | Unknown
  | Int of Targetint.t
  | Block of Var.t array option  (** Fields, when the block is immutable *)

(* Variables assigned by [Assign] are block parameters (see
   [Code.invariant]), so they never have a known value here, and the
   facts recorded about blocks containing them remain valid where these
   blocks are read. *)
let known_values p =
  let known = Array.make (Var.count ()) Unknown in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Block (_, a, _, Immutable, _)) -> known.(Var.idx x) <- Block (Some a)
          | Let (x, Block (_, _, _, Maybe_mutable, _)) -> known.(Var.idx x) <- Block None
          | Let (x, Constant (Int n)) -> known.(Var.idx x) <- Int n
          | _ -> ()))
    p.blocks;
  known

type context =
  { profile : Profile.t  (** Aggressive inlining? *)
  ; p : program
  ; live_vars : int array  (** Occurrence count of all variables *)
  ; inline_count : int ref  (** Inlining statistics *)
  ; env : info Var.Map.t  (** Functions that are candidate for inlining *)
  ; in_loop : bool Lazy.t  (** Whether the current block is in a loop *)
  ; has_closures : bool Lazy.t ref  (** Whether the current function contains closures *)
  ; current_function : Var.t option  (** Name of the current function *)
  ; enclosing_function : Var.t option
        (** Name of the function enclosing the current function *)
  ; known : known_value array  (** Known definitions of variables *)
  ; being_inlined : Var.Set.t  (** Functions whose body is being inlined *)
  ; local_refs : local_ref Var.Hashtbl.t
        (** References, with the function they are allocated in and their
            uses *)
  }
(** Current context into which we consider inlining some functions. *)

let cache ~info:{ cont = pc, _; _ } ref f =
  match !ref with
  | Some v -> v
  | None ->
      let v = f pc in
      ref := Some v;
      v

(** Does the function contain a loop? *)
let contains_loop ~context info =
  cache ~info info.loops (fun pc ->
      let rec traverse pc ((visited, loop) as accu) : _ * bool =
        if loop
        then accu
        else if Addr.Map.mem pc visited
        then visited, Addr.Map.find pc visited
        else
          let visited, loop =
            Code.fold_children
              context.p.blocks
              pc
              traverse
              (Addr.Map.add pc true visited, false)
          in
          Addr.Map.add pc false visited, loop
      in
      snd (traverse pc (Addr.Map.empty, false)))

let sum ~context f pc =
  let blocks = context.p.blocks in
  Code.traverse
    { fold = fold_children }
    (fun pc acc -> f (Addr.Map.find pc blocks) + acc)
    pc
    blocks
    0

let rec block_size ~inline_comparisons ~recurse ~context { branch; body; _ } =
  List.fold_left
    ~f:(fun n i ->
      match i with
      | Event _ -> n
      | Let
          ( _
          , Prim
              ( Extern
                  ( ( "caml_lessthan"
                    | "caml_lessequal"
                    | "caml_greaterthan"
                    | "caml_greaterequal"
                    | "caml_equal"
                    | "caml_notequal" )
                  , _ )
              , _ ) )
        when inline_comparisons ->
          (* Bias toward inlining functions containing polymorphic
             comparisons, such as min and max, in the hope that
             polymorphic comparisons can be specialized. *)
          n - 1
      | Let (f, Closure (_, (pc, _), _)) ->
          if recurse
          then
            match Var.Map.find f context.env with
            | exception Not_found -> size ~inline_comparisons ~recurse ~context pc + n + 1
            | info ->
                cache
                  ~info
                  info.full_size
                  (size ~inline_comparisons ~recurse:true ~context)
                + n
                + 1
          else n + 1
      | _ -> n + 1)
    ~init:
      (match branch with
      | Cond _ | Raise _ -> 2
      | Switch (_, a1) -> Array.length a1
      | _ -> 0)
    body

and size ~inline_comparisons ~recurse ~context =
  sum ~context (block_size ~inline_comparisons ~recurse ~context)

(** Size of the function body *)
let body_size ~context info =
  let inline_comparisons =
    match Config.target () with
    | `JavaScript -> false
    | `Wasm -> true
  in
  cache ~info info.body_size (size ~inline_comparisons ~recurse:false ~context)

(** Size of the function, including the size of the closures it contains *)
let full_size ~context info =
  cache ~info info.full_size (size ~inline_comparisons:false ~recurse:true ~context)

let closure_count_uncached ~context =
  sum ~context (fun { body; _ } ->
      List.fold_left
        ~f:(fun n i ->
          match i with
          | Let (_, Closure _) -> n + 1
          | _ -> n)
        ~init:0
        body)

(** Number of closures contained in the function *)
let closure_count ~context info =
  cache ~info info.closure_count (closure_count_uncached ~context)

(** Number of instructions in the function which look like
    initialization code. *)
let count_init_code ~context info =
  cache
    ~info
    info.init_code
    (sum ~context
    @@ fun { body; _ } ->
    List.fold_left
      ~f:(fun n i ->
        match i with
        | Let (_, (Closure _ | Field _ | Constant _ | Block _)) -> n + 1
        | Let (_, (Apply _ | Prim _ | Special _))
        | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> n)
      ~init:0
      body)

(** Whether the function returns a block. *)
let returns_a_block ~context info =
  cache ~info info.returns_a_block (fun pc ->
      let blocks = context.p.blocks in
      Code.traverse
        { fold = fold_children }
        (fun pc acc ->
          acc
          &&
          let block = Addr.Map.find pc blocks in
          match block.branch with
          | Return x -> (
              match Code.last_instr block.body with
              | Some (Let (x', Block _)) -> Var.equal x x'
              | _ -> false)
          | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Pushtrap _ | Poptrap _ -> true)
        pc
        blocks
        true)

(** List of parameters that corresponds to functions called once in
    the function body. *)
let interesting_parameters ~context info =
  let params = info.params in
  cache ~info info.interesting_params (fun pc ->
      let params = List.filter ~f:(fun x -> context.live_vars.(Var.idx x) = 1) params in
      if List.is_empty params
      then []
      else
        let blocks = context.p.blocks in
        Code.traverse
          { fold = fold_children }
          (fun pc lst ->
            let block = Addr.Map.find pc blocks in
            List.fold_left
              ~f:(fun lst i ->
                match i with
                | Let (_, Apply { f; args; _ }) when List.mem ~eq:Var.equal f params ->
                    (f, List.length args) :: lst
                | _ -> lst)
              ~init:lst
              block.body)
          pc
          blocks
          [])

(* Does the function call a field of one of its parameters, passing
   this parameter as an argument ([sub.expr sub e])? This is a form of
   recursion (open recursion through a record of closures, as in
   [Ast_mapper]) that the call graph does not show: inlining such a
   function where the parameter is known can expose a call to the
   function itself. *)
let open_recursion ~context info =
  cache ~info info.open_recursion
  @@ fun pc ->
  let blocks = context.p.blocks in
  let fields =
    Code.traverse
      { fold = fold_children }
      (fun pc acc ->
        List.fold_left
          ~f:(fun acc i ->
            match i with
            | Let (x, Field (y, _, _)) when List.mem ~eq:Var.equal y info.params ->
                Var.Map.add x y acc
            | _ -> acc)
          ~init:acc
          (Addr.Map.find pc blocks).body)
      pc
      blocks
      Var.Map.empty
  in
  (not (Var.Map.is_empty fields))
  && Code.traverse
       { fold = fold_children }
       (fun pc acc ->
         acc
         || List.exists
              ~f:(fun i ->
                match i with
                | Let (_, Apply { f; args; _ }) -> (
                    match Var.Map.find_opt f fields with
                    | Some y -> List.mem ~eq:Var.equal y args
                    | None -> false)
                | _ -> false)
              (Addr.Map.find pc blocks).body)
       pc
       blocks
       false

(*
   We are very aggressive at optimizing functor-like code, even if
   this might duplicate quite a lot of code, since this is likely to
   allow other optimizations: direct function calls, more precise dead
   code elimination, ...
*)
let functor_like ~context info =
  let should_inline =
    let high_inlining_limit () = Config.Param.functor_inlining_limit () in
    let low_inlining_limit () = Int.min 15 (high_inlining_limit ()) in
    let body_size () = body_size ~context info in
    let single_live_use () = context.live_vars.(Var.idx info.f) = 1 in
    match Config.target (), context.profile with
    | `Wasm, (O2 | O3) -> single_live_use () || body_size () <= high_inlining_limit ()
    | `Wasm, O1 -> body_size () <= low_inlining_limit ()
    | `JavaScript, (O1 | O2) -> false
    | `JavaScript, O3 -> body_size () <= low_inlining_limit ()
  in
  should_inline
  && (not info.recursive)
  && (not (open_recursion ~context info))
  &&
  match info.closure_hint with
  | Some { is_a_functor = true; _ } -> true
  | _ ->
      (not (contains_loop ~context info))
      && returns_a_block ~context info
      && count_init_code ~context info * 2 > body_size ~context info
      (* A large portion of the body is initialization code *)
      &&
      (* The closures defined in this function are small on average *)
      full_size ~context info - body_size ~context info
      <= 20 * closure_count ~context info

(* With Wasm, a function called directly is not inlined as easily by the
   engine as in JavaScript, and inlining it avoids converting its arguments
   and result (tagging and boxing): we inline slightly larger functions *)
let trivial_function ~context info =
  (not info.recursive)
  && (body_size ~context info
     <=
     match Config.target () with
     | `Wasm -> 4
     | `JavaScript -> 1)
  && closure_count ~context info = 0

(* With Wasm, we also inline functions which only select a value
   according to their argument, such as [function A -> t.a | B -> t.b]:
   a switch whose branches each return a constant or a field. Their size
   is mostly the switch, which is cheap and can often be resolved at the
   call site. *)
let selector_function ~context info =
  (match Config.target () with
    | `Wasm -> true
    | `JavaScript -> false)
  && (not info.recursive)
  && body_size ~context info <= 16
  && closure_count ~context info = 0
  &&
  let not_event i =
    match i with
    | Event _ -> false
    | _ -> true
  in
  let arm (pc, _) =
    let block = Addr.Map.find pc context.p.blocks in
    match block.branch, List.filter ~f:not_event block.body with
    | Return _, ([] | [ Let (_, (Field _ | Constant _)) ]) -> true
    | _ -> false
  in
  let block = Addr.Map.find (fst info.cont) context.p.blocks in
  List.is_empty (List.filter ~f:not_event block.body)
  &&
  match block.branch with
  | Switch (_, a) -> Array.for_all ~f:arm a
  | Cond (_, cont1, cont2) -> arm cont1 && arm cont2
  | _ -> false

(* The parameters of a function whose only uses are reads and updates of
   their contents, as for a reference that [Ref_unboxing] can unbox *)
let ref_parameters ~context info =
  cache ~info info.ref_params
  @@ fun pc ->
  let uses = Var.Hashtbl.create 16 in
  let other = Var.Hashtbl.create 16 in
  Code.traverse
    { fold = Code.fold_children }
    (fun pc () ->
      let block = Addr.Map.find pc context.p.blocks in
      List.iter
        ~f:(fun i ->
          match i with
          | Let (_, Field (x, 0, Non_float)) | Offset_ref (x, _) ->
              Var.Hashtbl.replace uses x ()
          | Set_field (x, 0, Non_float, y) ->
              Var.Hashtbl.replace uses x ();
              Var.Hashtbl.replace other y ()
          | _ -> Freevars.iter_instr_free_vars (fun y -> Var.Hashtbl.replace other y ()) i)
        block.body;
      Freevars.iter_last_free_var (fun y -> Var.Hashtbl.replace other y ()) block.branch)
    pc
    context.p.blocks
    ();
  List.filter
    ~f:(fun p -> Var.Hashtbl.mem uses p && not (Var.Hashtbl.mem other p))
    info.params

(*
  With Wasm, we inline functions which are passed a reference allocated in
  the current function: the reference can then be unboxed
  ([Ref_unboxing]), which avoids boxing the numbers it contains.
*)
let ref_argument_function ~context info args =
  let local_ref x =
    match Var.Hashtbl.find_opt context.local_refs x with
    | Some r -> Option.equal Var.equal r.ref_function context.current_function
    | None -> false
  in
  (* [context.local_refs] is empty unless targeting Wasm *)
  List.exists ~f:local_ref args
  && (not info.recursive)
  && closure_count ~context info = 0
  && body_size ~context info <= 60
  && List.compare_lengths args info.params = 0
  &&
  (* Whether the [i]-th parameter of function [f] is only read and
     updated *)
  let ref_param f i =
    match Var.Map.find_opt f context.env with
    | Some info' -> (
        match List.nth_opt info'.params i with
        | Some p -> List.mem ~eq:Var.equal p (ref_parameters ~context info')
        | None -> false)
    | None -> false
  in
  (* The reference can be unboxed once this function, and the other
     functions it is passed to, are inlined *)
  List.exists
    ~f:(fun (i, x) ->
      local_ref x
      && ref_param info.f i
      &&
      let r = Var.Hashtbl.find context.local_refs x in
      List.for_all ~f:(fun (g, j) -> ref_param g j) r.passed_to)
    (List.mapi ~f:(fun i x -> i, x) args)

(* Whether a function checks some condition: it performs no direct
   mutation (though it may call other functions), branches on a
   comparison, and raises on some path *)
let is_guard ~context info =
  cache ~info info.guard
  @@ fun pc ->
  let blocks =
    Code.traverse
      { fold = Code.fold_children }
      (fun pc l -> Addr.Map.find pc context.p.blocks :: l)
      pc
      context.p.blocks
      []
  in
  let defs = Var.Hashtbl.create 16 in
  List.iter
    ~f:(fun block ->
      List.iter
        ~f:(fun i ->
          match i with
          | Let (x, e) -> Var.Hashtbl.replace defs x e
          | _ -> ())
        block.body)
    blocks;
  let rec comparison v =
    match Var.Hashtbl.find_opt defs v with
    | Some (Prim ((Lt | Le | Ult | Eq _ | Neq _), _)) -> true
    | Some (Prim (Not, [ Pv w ])) -> comparison w
    | _ -> false
  in
  List.for_all
    ~f:(fun block ->
      List.for_all
        ~f:(fun i ->
          match i with
          | Let _ | Event _ -> true
          | Assign _ | Set_field _ | Offset_ref _ | Array_set _ -> false)
        block.body)
    blocks
  && List.exists
       ~f:(fun block ->
         match block.branch with
         | Cond (v, _, _) -> comparison v
         | _ -> false)
       blocks
  && List.exists
       ~f:(fun block ->
         match block.branch with
         | Raise _ -> true
         | _ -> false)
       blocks

(*
  With Wasm, we inline small functions which check their parameters (for
  instance, that an index is within bounds): once inlined, the comparison
  is known at the call site, where it can be used to remove other checks.
*)
let guard_function ~context info =
  (match Config.target () with
    | `Wasm -> true
    | `JavaScript -> false)
  && (not info.recursive)
  && closure_count ~context info = 0
  && body_size ~context info <= 10
  && is_guard ~context info

(*
  We inline small functions which are simple (no closure, no
  recursive) when one of the argument is a function that would get
  inlined afterwards.
*)
let rec small_function ~context info args =
  (not info.recursive)
  && body_size ~context info <= 15
  && closure_count ~context info = 0
  && (not (List.is_empty args))
  && not (Var.Map.is_empty (relevant_arguments ~context info args))

and relevant_arguments ~context info args =
  let relevant_params = interesting_parameters ~context info in
  List.fold_left2
    args
    info.params
    ~f:(fun m arg param ->
      if
        Var.Map.mem arg context.env
        && List.exists ~f:(fun (p, _) -> Var.equal p param) relevant_params
      then
        let info' = Var.Map.find arg context.env in
        let _, arity = List.find ~f:(fun (p, _) -> Var.equal p param) relevant_params in
        if
          List.compare_length_with info'.params ~len:arity = 0
          && should_inline
               ~context:
                 { context with
                   in_loop =
                     lazy (Lazy.force context.in_loop || contains_loop ~context info)
                 }
               info'
               []
        then Var.Map.add param arg m
        else m
      else m)
    ~init:Var.Map.empty

and should_inline ~context info args =
  if info.recursive && context.live_vars.(Var.idx info.f) > 1
  then false
  else
    match info.closure_hint with
    | Some { inline = Never_inline; _ } -> false
    | Some { inline = Always_inline; _ } -> true
    | _ ->
        (* Typically, in JavaScript implementations, a closure contains a
         pointer to (recursively) the contexts of its enclosing functions.
         The context of a function contains the variables bound in this
         function which are referred to from one of the enclosed function.
         To limit the risk of memory leaks, we try to avoid inlining functions
         containing closures if this makes these closures capture
         additional contexts shared with other closures.
         We still inline into toplevel functions ([Option.is_none
         context.enclosing_function]) since this results in significant
         performance improvements. *)
        (match Config.target (), Config.effects () with
          | `JavaScript, (`Disabled | `Cps) ->
              closure_count ~context info = 0
              || Option.is_none context.enclosing_function
              || Option.equal Var.equal info.enclosing_function context.current_function
              || (not (Lazy.force !(context.has_closures)))
                 && Option.equal
                      Var.equal
                      info.enclosing_function
                      context.enclosing_function
          | `Wasm, _ | `JavaScript, `Double_translation -> true
          | `JavaScript, (`Jspi | `Native) -> assert false)
        && (functor_like ~context info
           || (context.live_vars.(Var.idx info.f) = 1
              &&
              match Config.target () with
              | `Wasm when Lazy.force context.in_loop ->
                  (* Avoid inlining in a loop since, if the loop is not hot,
                   the code might never get optimized *)
                  body_size ~context info < 30 && not (contains_loop ~context info)
              | `JavaScript
                when Option.is_none context.current_function
                     && contains_loop ~context info ->
                  (* Avoid inlining loops at toplevel since the toplevel
                   code is less likely to get optimized *)
                  false
              | _ -> body_size ~context info < Config.Param.inlining_limit ())
           || trivial_function ~context info
           || selector_function ~context info
           || small_function ~context info args
           || ref_argument_function ~context info args
           || guard_function ~context info)

let trace_inlining ~context info x args =
  if debug ()
  then
    let sz = body_size ~context info in
    let sz' = full_size ~context info in
    Format.eprintf
      "%a <- %a%s: %b uses:%d size:%d/%d loop:%b rec:%b closures:%d init:%d \
       return_block:%b functor:%b small:%b@."
      Var.print
      x
      Var.print
      info.f
      (match Var.get_name info.f with
      | Some s -> "(" ^ s ^ ")"
      | None -> "")
      (should_inline ~context info args)
      context.live_vars.(Var.idx info.f)
      sz
      sz'
      (contains_loop ~context info)
      info.recursive
      (closure_count ~context info)
      (count_init_code ~context info)
      (returns_a_block ~context info)
      (functor_like ~context info)
      (small_function ~context info args)

(****)

(* Inlining a function used only once will leave an unused closure
   with an initial continuation pointing to a block belonging to
   another function. This removes these closures. *)

let remove_dead_closures_from_block ~live_vars p pc block =
  let is_dead_closure i =
    match i with
    | Let (f, Closure _) ->
        let f = Var.idx f in
        f < Array.length live_vars && live_vars.(f) = 0
    | _ -> false
  in
  if List.exists ~f:is_dead_closure block.body
  then
    { p with
      blocks =
        Addr.Map.add
          pc
          { block with
            body =
              List.fold_left block.body ~init:[] ~f:(fun acc i ->
                  match i, acc with
                  | Event _, Event _ :: prev ->
                      (* Avoid consecutive events (keep just the last one) *)
                      i :: prev
                  | _ -> if is_dead_closure i then acc else i :: acc)
              |> List.rev
          }
          p.blocks
    }
  else p

let remove_dead_closures ~live_vars p pc =
  Code.traverse
    { fold = fold_children }
    (fun pc p ->
      let block = Addr.Map.find pc p.blocks in
      remove_dead_closures_from_block ~live_vars p pc block)
    pc
    p.blocks
    p

(****)

let rewrite_block pc' pc blocks =
  let block = Addr.Map.find pc blocks in
  let block =
    match block.branch, pc' with
    | Return y, Some pc' -> { block with branch = Branch (pc', [ y ]) }
    | _ -> block
  in
  Addr.Map.add pc block blocks

let rewrite_closure blocks cont_pc clos_pc =
  Code.traverse
    { fold = Code.fold_children_skip_try_body }
    (rewrite_block cont_pc)
    clos_pc
    blocks
    blocks

(* The live blocks of a function body, including those of nested
   closures. In the function itself, [successors] gives the successors
   of a block, so that the branches of resolved conditionals can be
   left out. *)
let function_blocks p pc ~successors =
  let visited = Addr.Hashtbl.create 16 in
  let blocks = ref [] in
  let rec traverse ~nested pc =
    if not (Addr.Hashtbl.mem visited pc)
    then (
      Addr.Hashtbl.add visited pc ();
      let block = Addr.Map.find pc p.blocks in
      blocks := (pc, block) :: !blocks;
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (_, Closure (_, (pc', _), _)) -> traverse ~nested:true pc'
          | _ -> ());
      if nested
      then Code.fold_children p.blocks pc (fun pc' () -> traverse ~nested pc') ()
      else List.iter (successors block.branch) ~f:(fun (pc', _) -> traverse ~nested pc'))
  in
  traverse ~nested:false pc;
  !blocks

let rewrite_inlined_function p rem branch x params cont args =
  let blocks, cont_pc, free_pc =
    match rem, branch with
    | [], Return y when Var.equal x y ->
        (* We do not need a continuation block for tail calls *)
        p.blocks, None, p.free_pc
    | _ ->
        let fresh_addr = p.free_pc in
        let free_pc = fresh_addr + 1 in
        ( Addr.Map.add fresh_addr { params = [ x ]; body = rem; branch } p.blocks
        , Some fresh_addr
        , free_pc )
  in
  let blocks = rewrite_closure blocks cont_pc (fst cont) in
  (* We do not really need this intermediate block.
     It just avoids the need to find which function
     parameters are used in the function body. *)
  let fresh_addr = free_pc in
  let free_pc = fresh_addr + 1 in
  assert (List.compare_lengths args params = 0);
  let blocks =
    Addr.Map.add fresh_addr { params; body = []; branch = Branch cont } blocks
  in
  [], (Branch (fresh_addr, args), { p with blocks; free_pc })

(* The substitution applied to the body of an inlined function, mapping
   parameters and other variables to the values they are known to be
   equal to. *)
type substitution =
  { context : context
  ; subst : Var.t Var.Hashtbl.t
  }

let rec repr sub x =
  match Var.Hashtbl.find_opt sub.subst x with
  | Some y -> repr sub y
  | None -> x

let is_old_var sub x = Var.idx x < Array.length sub.context.live_vars

let known_idx sub i =
  if i < Array.length sub.context.known then sub.context.known.(i) else Unknown

let known sub x = known_idx sub (Var.idx (repr sub x))

(* [context.known] is not updated when function bodies are rewritten:
   a block built in a function inlined earlier may still be recorded
   with a parameter of this function as field, though this parameter
   is no longer bound. This is harmless as long as we only substitute
   variables bound by a [Let], which function parameters never are. *)
let useful sub y =
  Var.Map.mem y sub.context.env
  ||
  match known_idx sub (Var.idx y) with
  | Unknown -> false
  | Int _ | Block _ -> true

(* Record that [x] can be replaced by [y], if this is useful. Returns
   whether the substitution has been extended. *)
let add_substitution sub x y =
  let y = repr sub y in
  if
    (not (Var.equal x y))
    && is_old_var sub y
    && (not (Var.Hashtbl.mem sub.subst x))
    && useful sub y
  then (
    Var.Hashtbl.replace sub.subst x y;
    Var.propagate_name x y;
    true)
  else false

(* The continuation taken by a conditional or a switch on a known value *)
let resolved_branch sub branch =
  match branch with
  | Cond (x, cont1, cont2) -> (
      match known sub x with
      | Int n -> Some (if Targetint.is_zero n then cont2 else cont1)
      | Block _ -> Some cont1
      | Unknown -> None)
  | Switch (x, a) -> (
      match known sub x with
      | Int n ->
          let i = Targetint.to_int_exn n in
          if i >= 0 && i < Array.length a then Some a.(i) else None
      | Block _ | Unknown -> None)
  | Branch _ | Poptrap _ | Pushtrap _ | Return _ | Raise _ | Stop -> None

let successors sub branch =
  match resolved_branch sub branch with
  | Some cont -> [ cont ]
  | None -> (
      match branch with
      | Cond (_, cont1, cont2) -> [ cont1; cont2 ]
      | Branch cont | Poptrap cont -> [ cont ]
      | Switch (_, a) -> Array.to_list a
      | Pushtrap (cont, _, cont_h) -> [ cont; cont_h ]
      | Return _ | Raise _ | Stop -> [])

(* Traverse the blocks of the function body that are reachable given
   the known values, starting from the continuation [cont]. Fields of
   known immutable blocks are added to the substitution. Returns the
   blocks visited, the arguments passed to each block, the values
   assigned to block parameters, and whether the substitution was
   extended. *)
let scan_function_body sub p cont =
  let visited = Addr.Hashtbl.create 16 in
  let incoming = Addr.Hashtbl.create 16 in
  let add_incoming (pc, args) =
    Addr.Hashtbl.replace
      incoming
      pc
      (args :: Option.value ~default:[] (Addr.Hashtbl.find_opt incoming pc))
  in
  (* [Assign (x, y)] passes [y] as an argument to the block parameter
     [x] (see [Code.invariant]) *)
  let assigned = Var.Hashtbl.create 16 in
  let changed = ref false in
  let rec visit pc =
    if not (Addr.Hashtbl.mem visited pc)
    then (
      Addr.Hashtbl.add visited pc ();
      let block = Addr.Map.find pc p.blocks in
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Field (y, n, _)) -> (
              match known sub y with
              | Block (Some a) when n < Array.length a ->
                  if add_substitution sub x a.(n) then changed := true
              | _ -> ())
          | Assign (x, y) -> Var.Hashtbl.add assigned x y
          | _ -> ());
      List.iter (successors sub block.branch) ~f:(fun ((pc', _) as cont) ->
          add_incoming cont;
          visit pc'))
  in
  add_incoming cont;
  visit (fst cont);
  visited, incoming, assigned, !changed

(* Add to the substitution the block parameters that receive a single
   value, other than themselves. Returns whether the substitution was
   extended. *)
let substitute_block_parameters sub p ~incoming ~assigned =
  let changed = ref false in
  Addr.Hashtbl.iter
    (fun pc l ->
      let params = Array.of_list (Addr.Map.find pc p.blocks).params in
      (* The values received by each parameter, other than itself *)
      let vals = Array.make (Array.length params) `None in
      let add_val i y =
        let y = repr sub y in
        if not (Var.equal y params.(i))
        then
          match vals.(i) with
          | `None -> vals.(i) <- `One y
          | `One y' when Var.equal y y' -> ()
          | `One _ | `Many -> vals.(i) <- `Many
      in
      List.iter l ~f:(fun args -> List.iteri args ~f:add_val);
      Array.iteri params ~f:(fun i x ->
          List.iter (Var.Hashtbl.find_all assigned x) ~f:(add_val i));
      Array.iteri vals ~f:(fun i v ->
          match v with
          | `One y -> if add_substitution sub params.(i) y then changed := true
          | `None | `Many -> ()))
    incoming;
  !changed

(* Extend the substitution until a fixpoint is reached. Returns the
   blocks of the function body that are reachable given the known
   values. *)
let rec propagate_known_values sub p cont =
  let visited, incoming, assigned, changed = scan_function_body sub p cont in
  let changed' = substitute_block_parameters sub p ~incoming ~assigned in
  if changed || changed' then propagate_known_values sub p cont else visited

let add_use sub x =
  if is_old_var sub x
  then sub.context.live_vars.(Var.idx x) <- sub.context.live_vars.(Var.idx x) + 1

let remove_use sub x =
  if is_old_var sub x
  then sub.context.live_vars.(Var.idx x) <- sub.context.live_vars.(Var.idx x) - 1

let substitute_var sub x =
  let y = repr sub x in
  if not (Var.equal x y) then add_use sub y;
  y

(* Apply the substitution to the function body starting at [pc] and
   replace resolved conditionals and switches by branches. Returns the
   updated program and the original bodies of the reachable blocks. *)
let apply_substitution sub p pc ~visited =
  (* Blocks only reachable through resolved branches are dead: they
     are left unchanged, so that the occurrence counts do not include
     the uses they would get from the substitution. *)
  let blocks = function_blocks p pc ~successors:(successors sub) in
  let original_bodies = Addr.Hashtbl.create 16 in
  let p =
    List.fold_left blocks ~init:p ~f:(fun p (pc, block) ->
        let block =
          if Addr.Hashtbl.mem visited pc
          then (
            Addr.Hashtbl.add original_bodies pc block.body;
            match resolved_branch sub block.branch with
            | Some cont ->
                Freevars.iter_last_free_var (remove_use sub) block.branch;
                List.iter ~f:(add_use sub) (snd cont);
                { block with branch = Branch cont }
            | None -> block)
          else block
        in
        { p with
          blocks =
            Addr.Map.add
              pc
              (Subst.Excluding_Binders.block (substitute_var sub) block)
              p.blocks
        })
  in
  p, original_bodies

(* Remove the parameters that have been substituted, together with the
   corresponding arguments *)
let remove_substituted_parameters sub params args =
  List.fold_right2 params args ~init:([], []) ~f:(fun x y (params, args) ->
      if Var.Hashtbl.mem sub.subst x
      then (
        remove_use sub y;
        params, args)
      else x :: params, y :: args)

(* Simplify the body of an inlined function using what is known about
   the actual arguments: parameters are replaced by the arguments,
   conditionals and switches on known values are resolved, fields of
   known immutable blocks are replaced by their contents, and block
   parameters that receive a single value are replaced by this value.
   Calls to known closures that appear this way are then inlined in
   turn. This typically resolves optional arguments ([if opt then
   opt[0] else default]) in the same round.
   The parameters that have been replaced are removed, so that the
   actual arguments are not referenced anymore by the block binding
   the parameters. This keeps the occurrence count of these arguments
   accurate. The remaining parameters and arguments, as well as the
   updated continuation, are returned. *)
let rec inline_recursively ~context p params ((pc, cont_args) as cont) args =
  let sub = { context; subst = Var.Hashtbl.create 16 } in
  List.iter2 params args ~f:(fun x y -> ignore (add_substitution sub x y));
  if Var.Hashtbl.length sub.subst = 0
  then (* No known argument *) p, params, args, cont
  else
    let visited = propagate_known_values sub p cont in
    (* Perform the substitution everywhere before inlining, so that
       occurrence counts are accurate when deciding whether to inline. *)
    let p, original_bodies = apply_substitution sub p pc ~visited in
    let cont = pc, List.map ~f:(substitute_var sub) cont_args in
    let params, args = remove_substituted_parameters sub params args in
    let p = inline_substituted_calls ~context p pc original_bodies in
    p, params, args, cont

(* Inline the calls whose function has been substituted by a known
   closure in the body of an inlined function starting at [pc] *)
and inline_substituted_calls ~context p pc original_bodies =
  (* The calls inlined here end up in a loop if the call being inlined
     is in a loop or if they are in a loop of the inlined function *)
  let in_loop = lazy (blocks_in_loop p pc) in
  Addr.Hashtbl.fold
    (fun pc original_body p ->
      let context =
        { context with
          in_loop =
            lazy (Lazy.force context.in_loop || Addr.Set.mem pc (Lazy.force in_loop))
        }
      in
      let block = Addr.Map.find pc p.blocks in
      let body, (branch, p) =
        List.fold_right2
          ~f:(fun i i' (rem, state) ->
            match i, i' with
            | Let (_, Apply { f = f0; _ }), Let (x, Apply { f; args; _ })
              when (not (Var.equal f f0))
                   && (not (Var.Set.mem f context.being_inlined))
                   && Var.Map.mem f context.env
                   && List.compare_lengths args (Var.Map.find f context.env).params = 0 ->
                inline_function ~context i' x f args rem state
            | _ -> i' :: rem, state)
          original_body
          block.body
          ~init:([], (block.branch, p))
      in
      { p with blocks = Addr.Map.add pc { block with body; branch } p.blocks })
    original_bodies
    p

and inline_function ~context i x f args rem state =
  let info = Var.Map.find f context.env in
  let { params; cont; _ } = info in
  trace_inlining ~context info x args;
  if should_inline ~context info args
  then (
    let branch, p = state in
    incr context.inline_count;
    if closure_count ~context info > 0 then context.has_closures := lazy true;
    context.live_vars.(Var.idx f) <- context.live_vars.(Var.idx f) - 1;
    let p, params, cont =
      if context.live_vars.(Var.idx f) > 0
      then
        let p, _f, params, cont =
          Duplicate.closure p ~f ~params ~cont context.live_vars
        in
        (* It's ok to ignore [_f]: self-recursive functions never
           reach this point (live_vars >= 2 due to the self-reference,
           so should_inline returns false). Mutually-recursive
           functions are fine since their body does not reference
           themselves. *)
        p, params, cont
      else p, params, cont
    in
    let p, params, args, cont =
      inline_recursively
        ~context:{ context with being_inlined = Var.Set.add f context.being_inlined }
        p
        params
        cont
        args
    in
    rewrite_inlined_function p rem branch x params cont args)
  else i :: rem, state

let inline_in_block ~context pc block p =
  let body, (branch, p) =
    List.fold_right
      ~f:(fun i (rem, state) ->
        match i with
        | Let (x, Apply { f; args; exact }) when Var.Map.mem f context.env ->
            (* [f] is bound to a known closure, so the call is exact if the
               number of arguments matches, even when the flow analysis did
               not mark it as such (for instance, when [f] was substituted
               after the analysis was run). *)
            if exact || List.compare_lengths args (Var.Map.find f context.env).params = 0
            then inline_function ~context i x f args rem state
            else i :: rem, state
        | _ -> i :: rem, state)
      ~init:([], (block.branch, p))
      block.body
  in
  { p with blocks = Addr.Map.add pc { block with body; branch } p.blocks }

(* A single traversal, starting from the program entry point and entering
   closures where they are defined, as in [Ref_unboxing]. A reference is
   allocated before any of its uses is reached. *)
let local_refs p =
  let refs = Var.Hashtbl.create 16 in
  (* The variables in [refs], for a fast membership test *)
  let is_ref = BitSet.create' (Var.count ()) in
  let visited = BitSet.create' p.free_pc in
  let rec traverse name_opt pc =
    if not (BitSet.mem visited pc)
    then (
      BitSet.set visited pc;
      let other x =
        if BitSet.mem is_ref (Var.idx x)
        then (Var.Hashtbl.find refs x).only_accessed <- false
      in
      let access x =
        if BitSet.mem is_ref (Var.idx x)
        then
          let r = Var.Hashtbl.find refs x in
          if not (Option.equal Var.equal r.ref_function name_opt)
          then r.only_accessed <- false
      in
      let block = Addr.Map.find pc p.blocks in
      List.iter
        ~f:(fun i ->
          match i with
          | Let (x, Block (0, [| y |], (NotArray | Unknown), Maybe_mutable, _)) ->
              other y;
              BitSet.set is_ref (Var.idx x);
              Var.Hashtbl.replace
                refs
                x
                { ref_function = name_opt; only_accessed = true; passed_to = [] }
          | Let (_, Block (0, [| y |], _, _, _)) -> other y
          | Let (x, Closure (_, (pc', _), _)) ->
              Freevars.iter_instr_free_vars other i;
              traverse (Some x) pc'
          | Let (_, Field (x, 0, Non_float)) | Offset_ref (x, _) -> access x
          | Set_field (x, 0, Non_float, y) ->
              access x;
              other y
          | Let (_, Apply { f; args; exact = true }) ->
              other f;
              List.iteri
                ~f:(fun i x ->
                  if BitSet.mem is_ref (Var.idx x)
                  then (
                    let r = Var.Hashtbl.find refs x in
                    access x;
                    r.passed_to <- (f, i) :: r.passed_to))
                args
          | _ -> Freevars.iter_instr_free_vars other i)
        block.body;
      Freevars.iter_last_free_var other block.branch;
      Code.fold_children p.blocks pc (fun pc' () -> traverse name_opt pc') ())
  in
  traverse None p.start;
  Var.Hashtbl.filter_map_inplace
    (fun _ r -> if r.only_accessed then Some r else None)
    refs;
  refs

let inline ~profile ~inline_count p ~live_vars =
  if debug () then Format.eprintf "====== inlining ======@.";
  let local_refs =
    match Config.target () with
    | `Wasm -> local_refs p
    | `JavaScript -> Var.Hashtbl.create 1
  in
  (visit_closures
     p
     ~live_vars
     (fun ~recursive
          ~enclosing_function
          ~current_function
          ~closure_hint
          ~params
          ~cont:((pc, _) as cont)
          (context : context)
        ->
       let p = context.p in
       let has_closures = ref (lazy (closure_count_uncached ~context pc > 0)) in
       let in_loop = lazy (blocks_in_loop p pc) in
       let context =
         { context with has_closures; enclosing_function; current_function }
       in
       let p =
         Code.traverse
           { fold = Code.fold_children }
           (fun pc p ->
             let block = Addr.Map.find pc p.blocks in
             if
               (* Skip blocks with no call of known function *)
               List.for_all
                 ~f:(fun i ->
                   match i with
                   | Let (_, Apply { f; _ }) -> not (Var.Map.mem f context.env)
                   | _ -> true)
                 block.body
             then p
             else
               inline_in_block
                 ~context:
                   { context with in_loop = lazy (Addr.Set.mem pc (Lazy.force in_loop)) }
                 pc
                 block
                 p)
           pc
           p.blocks
           p
       in
       let p = remove_dead_closures ~live_vars p pc in
       let env =
         match current_function with
         | Some f ->
             Var.Map.add
               f
               { f
               ; params
               ; cont
               ; closure_hint
               ; enclosing_function
               ; recursive
               ; loops = ref None
               ; body_size = ref None
               ; full_size = ref None
               ; closure_count = ref None
               ; init_code = ref None
               ; returns_a_block = ref None
               ; open_recursion = ref None
               ; interesting_params = ref None
               ; ref_params = ref None
               ; guard = ref None
               }
               context.env
         | None -> context.env
       in
       { context with p; env })
     { profile
     ; p
     ; live_vars
     ; inline_count
     ; env = Var.Map.empty
     ; in_loop = lazy false
     ; has_closures = ref (lazy false)
     ; current_function = None
     ; enclosing_function = None
     ; known = known_values p
     ; being_inlined = Var.Set.empty
     ; local_refs
     })
    .p

(****)

let f ~profile p live_vars =
  let previous_p = p in
  let inline_count = ref 0 in
  Code.invariant p;
  let t = Timer.make () in
  let p = inline ~profile ~inline_count p ~live_vars in
  if times () then Format.eprintf "  inlining: %a@." Timer.print t;
  if stats () then Format.eprintf "Stats - inlining: %d inlined functions@." !inline_count;
  if debug_stats ()
  then Code.check_updates ~name:"inline" previous_p p ~updates:!inline_count;
  let p = Deadcode.remove_unused_blocks p in
  Code.invariant p;
  p
