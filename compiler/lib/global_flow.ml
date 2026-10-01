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

(*
The goal of the analysis is to get a good idea of which function might
be called where, and of which functions might be called from some
unknown location (which function 'escapes'). We also keep track of
blocks, to track functions across modules.
*)

open! Stdlib

let debug = Debug.find "global-flow"

let times = Debug.find "times"

open Code

module VarPairTbl = Hashtbl.Make (struct
  type t = Var.t * Var.t

  let hash (a, b) = (Var.idx a * 65599) + Var.idx b

  let equal (a, b) (c, d) = Var.equal a c && Var.equal b d
end)

let associated_list h x = Var.Hashtbl.find_opt h x |> Option.value ~default:[]

let add_to_list h x v = Var.Hashtbl.replace h x (v :: associated_list h x)

(****)

(* A variable is either let-bound, or a parameter, to which we
   associate a set of possible arguments.
*)
type def =
  | Expr of Code.expr
  | Phi of
      { known : Var.Set.t (* Known arguments *)
      ; others : bool (* Can there be other arguments *)
      ; unit : bool (* Whether we are propagating unit (used for typing) *)
      }

let undefined = Phi { known = Var.Set.empty; others = false; unit = false }

let is_undefined d =
  match d with
  | Expr _ -> false
  | Phi { known; others; unit } -> Var.Set.is_empty known && (not others) && not unit

type escape_status =
  | Escape
  | Escape_constant (* Escapes but we know the value is not modified *)
  | No

type mutable_fields =
  | No_field
  | Some_fields of IntSet.t
  | All_fields

type state =
  { vars : Var.ISet.t (* Set of all variables considered *)
  ; deps : Var.t list Var.Tbl.t (* Dependency between variables *)
  ; defs : def array (* Definition of each variable *)
  ; variable_may_escape : escape_status array
        (* Any value bound to this variable may escape *)
  ; variable_mutable_fields : mutable_fields array
        (* Any value bound to this variable may be mutable *)
  ; may_escape : escape_status array (* This value may escape *)
  ; mutable_fields : mutable_fields array (* This value may be mutable *)
  ; return_values : Var.Set.t Var.Map.t
        (* Set of variables holding return values of each function *)
  ; functions_from_returned_value : Var.t list Var.Hashtbl.t
        (* Functions associated to each return value *)
  ; known_cases : int list Var.Hashtbl.t
        (* Possible tags for a block after a [switch]. This is used to
           get a more precise approximation of the effect of a field
           access [Field] *)
  ; applied_functions : unit VarPairTbl.t
        (* Functions that have been already considered at a call site.
           This is to avoid repeated computations *)
  ; function_call_sites : Var.t list Var.Hashtbl.t
        (* Known call sites of each functions *)
  ; cps_versions : Var.t Var.Hashtbl.t
        (* Double translation: CPS version of functions with two versions,
           which share their closure (see [Effects.rewrite_direct_block]) *)
  ; cps_closures : (Var.t * Var.t) Var.Hashtbl.t
        (* Double translation: the two versions of the function bound to a
           variable by [caml_cps_closure] *)
  ; cps_calls : Var.Set.t (* Variables bound to the result of a CPS call *)
  ; fast : bool
  }

let add_var st x = Var.ISet.add st.vars x

(* x depends on y *)
let add_dep st x y = Var.Tbl.set st.deps y (x :: Var.Tbl.get st.deps y)

let add_expr_def st x e =
  add_var st x;
  let idx = Var.idx x in
  assert (is_undefined st.defs.(idx));
  st.defs.(idx) <- Expr e

let add_assign_def st x y =
  add_var st x;
  add_dep st x y;
  let idx = Var.idx x in
  match st.defs.(idx) with
  | Expr _ -> assert false
  | Phi { known; others; unit } ->
      st.defs.(idx) <- Phi { known = Var.Set.add y known; others; unit }

let add_unit_def st x =
  add_var st x;
  let idx = Var.idx x in
  match st.defs.(idx) with
  | Expr _ -> assert false
  | Phi { known; others; _ } -> st.defs.(idx) <- Phi { known; others; unit = true }

let add_param_def st x =
  add_var st x;
  let idx = Var.idx x in
  assert (is_undefined st.defs.(idx));
  if st.fast
  then st.defs.(idx) <- Phi { known = Var.Set.empty; others = true; unit = false }

(* The version of function [g] which is called at call site [call], and
   whether the last argument of the call is a continuation which is passed
   the result of the call rather than passed to the function. With double
   translation, a function with two versions is represented by its
   direct-style version, and a CPS call calls its CPS version. A CPS call to
   a function without CPS version calls it in direct style and passes the
   result to the continuation. *)
let called_version ~cps_calls ~cps_versions ~call g =
  if Var.Set.mem call cps_calls
  then
    match Var.Hashtbl.find_opt cps_versions g with
    | Some c -> c, false
    | None -> g, true
  else g, false

let rec arg_deps st ?ignore params args =
  match params, args with
  | x :: params, y :: args ->
      (* This is to deal with the [else] clause of a conditional,
         where we know that the value of the tested variable is 0. *)
      (match ignore with
      | Some y' when Var.equal y y' -> add_unit_def st x
      | _ -> add_assign_def st x y);
      arg_deps st params args
  | [], [] -> ()
  | _ -> assert false

let cont_deps blocks st ?ignore (pc, args) =
  let block = Addr.Map.find pc blocks in
  arg_deps st ?ignore block.params args

let do_escape st level x =
  let idx = Var.idx x in
  match level, st.variable_may_escape.(idx) with
  | Escape, (Escape_constant | No) | Escape_constant, No ->
      st.variable_may_escape.(idx) <- level
  | Escape, Escape | Escape_constant, (Escape | Escape_constant) | No, _ -> ()

let possibly_mutable st x = st.variable_mutable_fields.(Var.idx x) <- All_fields

let field_possibly_mutable st x n =
  match st.variable_mutable_fields.(Var.idx x) with
  | No_field -> st.variable_mutable_fields.(Var.idx x) <- Some_fields (IntSet.singleton n)
  | Some_fields s ->
      st.variable_mutable_fields.(Var.idx x) <- Some_fields (IntSet.add n s)
  | All_fields -> ()

let expr_deps blocks st x e =
  match e with
  | Constant _
  | Prim
      ( (Vectlength _ | Not | IsInt _ | Eq _ | Neq _ | Lt | Le | Ult | Wasm_conversion _)
      , _ )
  | Block _ -> ()
  | Special _ -> ()
  | Prim
      ( ( Extern
            ( ( "caml_check_bound"
              | "caml_check_bound_float"
              | "caml_check_bound_gen"
              | "caml_array_unsafe_get"
              | "caml_floatarray_unsafe_get" )
            , _ )
        | Array_get _ )
      , l ) ->
      (* The analysis knows about these primitives, and will compute
         an approximation of the value they return based on an
         approximation of their arguments *)
      (if st.fast
       then
         match e with
         | Prim
             ( ( Array_get _
               | Extern (("caml_array_unsafe_get" | "caml_floatarray_unsafe_get"), _) )
             , Pv x :: _ ) ->
             (* In fast mode, the contents of arrays are not tracked. The
                bound checking primitives return their array argument, so
                there is no need to make it escape. *)
             do_escape st Escape x
         | _ -> ());
      List.iter
        ~f:(fun a ->
          match a with
          | Pc _ -> ()
          | Pv y -> add_dep st x y)
        l
  | Prim (Extern (name, _), l) ->
      (* Set the escape status of the arguments *)
      let ka =
        match Primitive.kind_args name with
        | Some l -> l
        | None -> (
            match Primitive.kind name with
            | `Mutable | `Mutator -> []
            | `Pure -> List.map l ~f:(fun _ -> `Const))
      in
      let rec loop args ka =
        match args, ka with
        | [], _ -> ()
        | Pc _ :: ax, [] -> loop ax []
        | Pv a :: ax, [] ->
            do_escape st Escape a;
            loop ax []
        | a :: ax, k :: kx ->
            (match a, k with
            | Pc _, _ -> ()
            | Pv v, `Const -> do_escape st Escape_constant v
            | Pv v, `Shallow_const -> (
                match st.defs.(Var.idx v) with
                | Expr (Block (_, a, _, _, _)) ->
                    Array.iter a ~f:(fun x -> do_escape st Escape x)
                | _ -> do_escape st Escape v)
            | Pv v, `Object_literal -> (
                match st.defs.(Var.idx v) with
                | Expr (Block (_, a, _, _, _)) ->
                    Array.iter a ~f:(fun x ->
                        match st.defs.(Var.idx x) with
                        | Expr (Block (_, [| _k; v |], _, _, _)) -> do_escape st Escape v
                        | _ -> do_escape st Escape x)
                | _ -> do_escape st Escape v)
            | Pv v, `Mutable -> do_escape st Escape v);
            loop ax kx
      in
      loop l ka
  | Apply { f; args; _ } -> (
      add_dep st x f;
      (* If [f] is obviously a function, we can add appropriate
         dependencies right now. This speeds up the analysis
         significantly. *)
      match st.defs.(Var.idx f) with
      | Expr (Closure (params, _, _))
        when List.compare_lengths args params = 0 && not (Var.Set.mem x st.cps_calls) ->
          VarPairTbl.add st.applied_functions (x, f) ();
          add_to_list st.function_call_sites f x;
          if st.fast
          then List.iter ~f:(fun a -> do_escape st Escape a) args
          else List.iter2 ~f:(fun p a -> add_assign_def st p a) params args
      | _ -> ())
  | Closure (l, cont, _) ->
      List.iter l ~f:(fun x -> add_param_def st x);
      cont_deps blocks st cont
  | Field (y, _, _) -> add_dep st x y

let program_deps st { start; blocks; _ } =
  Code.traverse
    { Code.fold = Code.fold_children }
    (fun pc () ->
      match Addr.Map.find pc blocks with
      | { branch = Return x; _ } -> do_escape st Escape x
      | _ -> ())
    start
    blocks
    ();
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Prim (Extern ("caml_cps_closure", _), [ Pv d; Pv c ])) ->
              (* Double translation: the closure of both versions of a
                 function, represented by its direct-style version *)
              Var.Hashtbl.replace st.cps_versions d c;
              Var.Hashtbl.replace st.cps_closures x (d, c);
              add_assign_def st x d
          | Let (x, e) ->
              add_expr_def st x e;
              expr_deps blocks st x e
          | Assign (x, y) -> add_assign_def st x y
          | Set_field (x, n, _, y) ->
              field_possibly_mutable st x n;
              do_escape st Escape y
          | Array_set (x, _, y) ->
              possibly_mutable st x;
              do_escape st Escape y
          | Event _ | Offset_ref _ -> ());
      match block.branch with
      | Return _ | Stop -> ()
      | Raise (x, _) -> do_escape st Escape x
      | Branch cont | Poptrap cont -> cont_deps blocks st cont
      | Cond (x, cont1, cont2) ->
          cont_deps blocks st cont1;
          cont_deps blocks st ~ignore:x cont2
      | Switch (x, a1) -> (
          Array.iter a1 ~f:(fun cont -> cont_deps blocks st cont);
          if not st.fast
          then
            (* looking up the def of x is fine here, because the tag
               we're looking for is at addr [pc - 2] (see
               parse_bytecode.ml) and [Addr.Map.iter] iterate in
               increasing order *)
            match st.defs.(Code.Var.idx x) with
            | Expr (Prim (Extern ("%direct_obj_tag", _), [ Pv b ])) ->
                let h = Addr.Hashtbl.create 16 in
                Array.iteri a1 ~f:(fun i (pc, _) ->
                    Addr.Hashtbl.replace
                      h
                      pc
                      (i :: (Addr.Hashtbl.find_opt h pc |> Option.value ~default:[])));
                Addr.Hashtbl.iter
                  (fun pc tags ->
                    let block = Addr.Map.find pc blocks in
                    List.iter
                      ~f:(fun i ->
                        match i with
                        | Let (y, Field (x', _, _)) when Var.equal b x' ->
                            Var.Hashtbl.add st.known_cases y tags
                        | _ -> ())
                      block.body)
                  h
            | Expr _ | Phi _ -> ())
      | Pushtrap (cont, x, cont_h) ->
          add_var st x;
          st.defs.(Var.idx x) <-
            Phi { known = Var.Set.empty; others = true; unit = false };
          cont_deps blocks st cont_h;
          cont_deps blocks st cont)
    blocks

(* For each variable, we keep track of which values, function or
   block, it may contain. Other kinds of values are not relevant and
   just ignored. We lose a lot of information when going to [Top]
   since we have to assume that all functions might escape. So, having
   possibly unknown values does not move us to [Top]; we use a flag
   for that instead. *)
type approx =
  | Top
  | Values of
      { known : Var.Set.t (* List of possible values (functions and blocks) *)
      ; others : bool (* Whether other functions or blocks are possible *)
      }

module Domain = struct
  type t = approx

  let bot = Values { known = Var.Set.empty; others = false }

  let others = Values { known = Var.Set.empty; others = true }

  let singleton x = Values { known = Var.Set.singleton x; others = false }

  let equal x y =
    match x, y with
    | Top, Top -> true
    | Values { known; others }, Values { known = known'; others = others' } ->
        Var.Set.equal known known' && Bool.equal others others'
    | Top, Values _ | Values _, Top -> false

  let higher_escape_status s s' =
    match s, s' with
    | Escape, Escape -> false
    | Escape, (Escape_constant | No) -> true
    | Escape_constant, (Escape | Escape_constant) -> false
    | Escape_constant, No -> true
    | No, (Escape | Escape_constant | No) -> false

  let rec value_escape ~update ~st ~approx s x =
    let idx = Var.idx x in
    if higher_escape_status s st.may_escape.(idx)
    then (
      st.may_escape.(idx) <- s;
      match st.defs.(idx) with
      | Expr (Block (_, a, _, mut, _)) -> (
          Array.iter ~f:(fun y -> variable_escape ~update ~st ~approx s y) a;
          match s, mut with
          | Escape, Maybe_mutable ->
              st.mutable_fields.(Var.idx x) <- All_fields;
              update ~children:true x
          | (Escape_constant | No), _ | Escape, Immutable -> ())
      | Expr (Closure (params, _, _)) ->
          List.iter
            ~f:(fun y ->
              (match st.defs.(Var.idx y) with
              | Phi p -> st.defs.(Var.idx y) <- Phi { p with others = true }
              | Expr _ -> assert false);
              update ~children:false y)
            params;
          Var.Set.iter
            (fun y -> variable_escape ~update ~st ~approx s y)
            (Var.Map.find x st.return_values);
          (* The CPS version shares the closure *)
          Option.iter
            ~f:(fun c -> value_escape ~update ~st ~approx s c)
            (Var.Hashtbl.find_opt st.cps_versions x)
      | _ -> ())

  and variable_escape ~update ~st ~approx s x =
    if higher_escape_status s st.variable_may_escape.(Var.idx x)
    then (
      st.variable_may_escape.(Var.idx x) <- s;
      approx_escape ~update ~st ~approx s (Var.Tbl.get approx x))

  and approx_escape ~update ~st ~approx s a =
    match a with
    | Top -> ()
    | Values { known; _ } ->
        Var.Set.iter (fun x -> value_escape ~update ~st ~approx s x) known

  let join ~update ~st ~approx x y =
    match x, y with
    | Top, _ ->
        approx_escape ~update ~st ~approx Escape y;
        Top
    | _, Top ->
        approx_escape ~update ~st ~approx Escape x;
        Top
    | Values { known; others }, Values { known = known'; others = others' } ->
        Values { known = Var.Set.union known known'; others = others || others' }

  let join_set ~update ~st ~approx ?others:(o = false) f s =
    Var.Set.fold
      (fun x a -> join ~update ~st ~approx (f x) a)
      s
      (if o then others else bot)

  let mark_mutable ~update ~st a mutable_fields =
    match a with
    | Top -> ()
    | Values { known; _ } ->
        Var.Set.iter
          (fun x ->
            match st.defs.(Var.idx x) with
            | Expr (Block (_, _, _, Maybe_mutable, _)) -> (
                match st.mutable_fields.(Var.idx x), mutable_fields with
                | _, No_field -> ()
                | No_field, _ ->
                    st.mutable_fields.(Var.idx x) <- mutable_fields;
                    update ~children:true x
                | Some_fields s, Some_fields s' ->
                    if IntSet.exists (fun i -> not (IntSet.mem i s)) s'
                    then (
                      st.mutable_fields.(Var.idx x) <- Some_fields (IntSet.union s s');
                      update ~children:true x)
                | Some_fields _, All_fields ->
                    st.mutable_fields.(Var.idx x) <- All_fields;
                    update ~children:true x
                | All_fields, _ -> ())
            | Expr (Block (_, _, _, Immutable, _)) | Expr (Closure _) -> ()
            | Phi _ | Expr _ -> assert false)
          known
end

let propagate st ~update approx x =
  match st.defs.(Var.idx x) with
  | Phi { known; others; _ } ->
      Domain.join_set ~update ~st ~approx ~others (fun y -> Var.Tbl.get approx y) known
  | Expr e -> (
      match e with
      | Constant _ ->
          (* A constant cannot contain a function *)
          Domain.bot
      | Closure _ | Block _ -> Domain.singleton x
      | Field (y, n, _) -> (
          match Var.Tbl.get approx y with
          | Values { known; others } ->
              let tags = Var.Hashtbl.find_opt st.known_cases x in
              Domain.join_set
                ~others
                ~update
                ~st
                ~approx
                (fun z ->
                  match st.defs.(Var.idx z) with
                  | Expr (Block (t, a, _, _, _))
                    when n < Array.length a
                         &&
                         match tags with
                         | Some tags -> List.mem ~eq:Int.equal t tags
                         | None -> true ->
                      let t = a.(n) in
                      let m =
                        match st.mutable_fields.(Var.idx z) with
                        | No_field -> false
                        | Some_fields s -> IntSet.mem n s
                        | All_fields -> true
                      in
                      if not m then add_dep st x z;
                      add_dep st x t;
                      let a = Var.Tbl.get approx t in
                      if m then Domain.join ~update ~st ~approx Domain.others a else a
                  | Expr (Block _ | Closure _) -> Domain.bot
                  | Phi _ | Expr _ -> assert false)
                known
          | Top -> Top)
      | Prim
          ( Extern
              (("caml_check_bound" | "caml_check_bound_float" | "caml_check_bound_gen"), _)
          , [ Pv y; _ ] ) -> Var.Tbl.get approx y
      | Prim
          ( ( Array_get _
            | Extern (("caml_array_unsafe_get" | "caml_floatarray_unsafe_get"), _) )
          , [ Pv y; _ ] ) -> (
          if st.fast
          then Domain.others
          else
            match Var.Tbl.get approx y with
            | Values { known; others } ->
                Domain.join_set
                  ~update
                  ~st
                  ~approx
                  ~others
                  (fun z ->
                    match st.defs.(Var.idx z) with
                    | Expr (Block (_, lst, _, _, _)) ->
                        let m =
                          match st.mutable_fields.(Var.idx z) with
                          | No_field -> false
                          | Some_fields _ | All_fields -> true
                        in
                        if not m then add_dep st x z;
                        Array.iter ~f:(fun t -> add_dep st x t) lst;
                        let a =
                          Array.fold_left
                            ~f:(fun acc t ->
                              Domain.join ~update ~st ~approx (Var.Tbl.get approx t) acc)
                            ~init:Domain.bot
                            lst
                        in
                        if m then Domain.join ~update ~st ~approx Domain.others a else a
                    | Expr (Closure _) -> Domain.bot
                    | Phi _ | Expr _ -> assert false)
                  known
            | Top -> Top)
      | Prim (Array_get _, _) -> Domain.others
      | Prim
          ( ( Vectlength _
            | Not
            | IsInt _
            | Eq _
            | Neq _
            | Lt
            | Le
            | Ult
            | Wasm_conversion _ )
          , _ ) ->
          (* The result of these primitive is neither a function nor a
             block *)
          Domain.bot
      | Prim (Extern _, _) -> Domain.others
      | Special _ -> Domain.others
      | Apply { f; args; _ } -> (
          match Var.Tbl.get approx f with
          | Values { known; others } ->
              if others
              then
                List.iter
                  ~f:(fun y -> Domain.variable_escape ~update ~st ~approx Escape y)
                  args;
              Domain.join_set
                ~update
                ~st
                ~approx
                ~others
                (fun g0 ->
                  let g, cont =
                    called_version
                      ~cps_calls:st.cps_calls
                      ~cps_versions:st.cps_versions
                      ~call:x
                      g0
                  in
                  let direct_args, k =
                    if cont
                    then
                      match List.split_last args with
                      | Some (l, k) -> l, Some k
                      | None -> assert false
                    else args, None
                  in
                  match st.defs.(Var.idx g) with
                  | Expr (Closure (params, _, _))
                    when List.compare_lengths direct_args params = 0 -> (
                      if not (VarPairTbl.mem st.applied_functions (x, g))
                      then (
                        VarPairTbl.add st.applied_functions (x, g) ();
                        add_to_list st.function_call_sites g x;
                        if st.fast
                        then
                          List.iter
                            ~f:(fun y ->
                              Domain.variable_escape ~update ~st ~approx Escape y)
                            args
                        else
                          List.iter2
                            ~f:(fun p a ->
                              add_assign_def st p a;
                              update ~children:false p)
                            params
                            direct_args);
                      match k with
                      | None ->
                          Domain.join_set
                            ~update
                            ~st
                            ~approx
                            (fun y -> Var.Tbl.get approx y)
                            (Var.Map.find g st.return_values)
                      | Some k ->
                          (* The result is passed to the continuation, which
                             is not tracked *)
                          Domain.variable_escape ~update ~st ~approx Escape k;
                          Var.Set.iter
                            (fun y -> Domain.variable_escape ~update ~st ~approx Escape y)
                            (Var.Map.find g st.return_values);
                          Domain.others)
                  | Expr (Closure (_, _, _)) ->
                      (* The function is partially applied or over applied.
                         With double translation, both versions escape
                         (see [Domain.value_escape]). *)
                      List.iter
                        ~f:(fun y -> Domain.variable_escape ~update ~st ~approx Escape y)
                        args;
                      Domain.variable_escape ~update ~st ~approx Escape g0;
                      Domain.others
                  | Expr (Block _) -> Domain.bot
                  | Phi _ | Expr _ -> assert false)
                known
          | Top ->
              List.iter
                ~f:(fun y -> Domain.variable_escape ~update ~st ~approx Escape y)
                args;
              Top))

let propagate st ~update approx x =
  let res = propagate st ~update approx x in
  match res with
  | Values { known; _ } when Var.Set.compare_cardinal_with known 200 >= 0 ->
      (* When the set of possible values gets too large, we give up and
         just forget about it. This is crucial to make the analysis
         terminate in a reasonable amount of time. This happens when
         our analysis is very imprecise (for instance, with
         [List.map]), so we may not lose too much by doing that. *)
      if debug () then Format.eprintf "TOP %a@." Var.print x;
      Domain.approx_escape ~update ~st ~approx Escape res;
      Top
  | Values _ ->
      (match st.variable_may_escape.(Var.idx x) with
      | (Escape | Escape_constant) as s -> Domain.approx_escape ~update ~st ~approx s res
      | No -> ());
      (match st.variable_mutable_fields.(Var.idx x) with
      | No_field -> ()
      | (Some_fields _ | All_fields) as s -> Domain.mark_mutable ~update ~st res s);
      res
  | Top -> Top

module G = Dgraph.Make_Imperative (Var) (Var.ISet) (Var.Tbl)
module Solver = G.Solver (Domain)

let print_escape_status f s =
  Format.pp_print_string
    f
    (match s with
    | Escape -> "Y"
    | Escape_constant -> "y"
    | No -> "n")

let print_mutable_fields f s =
  match s with
  | No_field -> Format.fprintf f "no"
  | Some_fields s ->
      Format.fprintf
        f
        "{%a}"
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.fprintf f ", ")
           Format.pp_print_int)
        (IntSet.elements s)
  | All_fields -> Format.fprintf f "yes"

let print_approx st f a =
  match a with
  | Top -> Format.fprintf f "top"
  | Values { known; others } ->
      Format.fprintf
        f
        "{%a/%b}"
        (Format.pp_print_list
           ~pp_sep:(fun f () -> Format.fprintf f ", ")
           (fun f x ->
             Format.fprintf
               f
               "%a(%s)"
               Var.print
               x
               (match st.defs.(Var.idx x) with
               | Expr (Closure _) -> "C"
               | Expr (Block _) -> (
                   "B"
                   ^
                   match st.may_escape.(Var.idx x) with
                   | Escape -> "X"
                   | _ -> "")
               | _ -> "O")))
        (Var.Set.elements known)
        others

let solver st =
  let g =
    { G.domain = st.vars
    ; G.iter_children =
        (fun f x ->
          List.iter ~f (Var.Tbl.get st.deps x);
          List.iter
            ~f:(fun g -> List.iter ~f (associated_list st.function_call_sites g))
            (associated_list st.functions_from_returned_value x))
    }
  in
  let res = Solver.f' () g (propagate st) in
  if debug ()
  then
    Solver.check g res (propagate st) (fun x a b ->
        Format.eprintf
          "Incorrect value: %a: %a -> %a@."
          Var.print
          x
          (print_approx st)
          a
          (print_approx st)
          b);
  res

(****)

type info =
  { info_defs : def array
  ; info_approximation : Domain.t Var.Tbl.t
  ; info_may_escape : Var.ISet.t
  ; info_variable_may_escape : escape_status array
  ; info_return_vals : Var.Set.t Var.Map.t
  ; info_cps_versions : Var.t Var.Hashtbl.t
  ; info_cps_closures : (Var.t * Var.t) Var.Hashtbl.t
  ; info_cps_calls : Var.Set.t
  }

let f ?(cps_calls = Var.Set.empty) ~fast p =
  let t = Timer.make () in
  let t1 = Timer.make () in
  let rets = return_values p in
  let nv = Var.count () in
  let vars = Var.ISet.empty () in
  let deps = Var.Tbl.make () [] in
  let defs = Array.make nv undefined in
  let variable_may_escape = Array.make nv No in
  let variable_mutable_fields = Array.make nv No_field in
  let may_escape = Array.make nv No in
  let mutable_fields = Array.make nv No_field in
  let functions_from_returned_value = Var.Hashtbl.create 128 in
  Var.Map.iter
    (fun f s -> Var.Set.iter (fun x -> add_to_list functions_from_returned_value x f) s)
    rets;
  let st =
    { vars
    ; deps
    ; defs
    ; return_values = rets
    ; functions_from_returned_value
    ; variable_may_escape
    ; variable_mutable_fields
    ; may_escape
    ; mutable_fields
    ; known_cases = Var.Hashtbl.create 16
    ; applied_functions = VarPairTbl.create 16
    ; fast
    ; function_call_sites = Var.Hashtbl.create 128
    ; cps_versions = Var.Hashtbl.create 16
    ; cps_closures = Var.Hashtbl.create 16
    ; cps_calls
    }
  in
  program_deps st p;
  if times ()
  then Format.eprintf "    global flow analysis (initialize): %a@." Timer.print t1;
  let t2 = Timer.make () in
  let approximation = solver st in
  if times () then Format.eprintf "    global flow analysis (solve): %a@." Timer.print t2;
  if times () then Format.eprintf "  global flow analysis: %a@." Timer.print t;
  if debug ()
  then
    Var.ISet.iter
      (fun x ->
        let s = Var.Tbl.get approximation x in
        if not (Domain.equal s Domain.bot)
        then
          match s with
          | Top -> Format.eprintf "%a: top@." Var.print x
          | Values _ ->
              Format.eprintf
                "%a: %a mut:%a vmut:%a vesc:%a esc:%a@."
                Var.print
                x
                (print_approx st)
                s
                print_mutable_fields
                st.mutable_fields.(Var.idx x)
                print_mutable_fields
                st.variable_mutable_fields.(Var.idx x)
                print_escape_status
                st.variable_may_escape.(Var.idx x)
                print_escape_status
                st.may_escape.(Var.idx x))
      vars;
  let info_variable_may_escape = variable_may_escape in
  let info_may_escape = Var.ISet.empty () in
  Array.iteri
    ~f:(fun i s ->
      match s with
      | Escape_constant | Escape -> Var.ISet.add info_may_escape (Var.of_idx i)
      | No -> ())
    may_escape;
  ( st
  , { info_defs = defs
    ; info_approximation = approximation
    ; info_variable_may_escape
    ; info_may_escape
    ; info_return_vals = rets
    ; info_cps_versions = st.cps_versions
    ; info_cps_closures = st.cps_closures
    ; info_cps_calls = cps_calls
    } )

let get_approx info x =
  (* Later passes (lambda lifting, specialization) can introduce new
     variables, which are unknown to the analysis *)
  if Var.idx x < Var.Tbl.length info.info_approximation
  then Var.Tbl.get info.info_approximation x
  else Top

let exact_call info f n =
  match get_approx info f with
  | Top | Values { others = true; _ } -> false
  | Values { known; others = false } ->
      Var.Set.for_all
        (fun g ->
          match info.info_defs.(Var.idx g) with
          | Expr (Closure (params, _, _)) -> List.compare_length_with params ~len:n = 0
          | Expr (Block _) -> true
          | Expr _ | Phi _ -> assert false)
        known

let called_version info ~call g =
  called_version
    ~cps_calls:info.info_cps_calls
    ~cps_versions:info.info_cps_versions
    ~call
    g

let call_results state info ~call f ~nargs =
  match get_approx info f with
  | Top | Values { others = true; _ } -> None
  | Values { known; others = false } ->
      Var.Set.fold
        (fun g acc ->
          match acc with
          | None -> None
          | Some l -> (
              let g, cont = called_version info ~call g in
              match state.defs.(Var.idx g) with
              | Expr (Closure (params, _, _))
                when (not cont) && List.compare_length_with params ~len:nargs = 0 ->
                  Some ((g, params, Var.Map.find g state.return_values) :: l)
              | Expr (Closure _) ->
                  (* The result is passed to a continuation, or the function
                     is partially applied or over applied *)
                  None
              | Expr (Block _) -> acc
              | Expr _ | Phi _ -> None))
        known
        (Some [])

let get_unique_closure info ~call f =
  match get_approx info f with
  | Top | Values { others = true; _ } -> None
  | Values { known; others = false } -> (
      match
        Var.Set.fold
          (fun g acc ->
            match info.info_defs.(Var.idx g) with
            | Expr (Closure (params, _, _)) -> (
                match acc with
                | None -> Some (Some (g, params))
                | Some (Some _) -> Some None
                | Some None -> acc)
            | Expr (Block _) -> acc
            | Expr _ | Phi _ -> assert false)
          known
          None
      with
      | None | Some None -> None
      | Some (Some (g, params)) -> (
          let g', cont = called_version info ~call g in
          if Var.equal g g'
          then Some (g, params, cont)
          else
            match info.info_defs.(Var.idx g') with
            | Expr (Closure (params, _, _)) -> Some (g', params, cont)
            | _ -> assert false))

let update_def info x expr =
  let idx = Code.Var.idx x in
  info.info_defs.(idx) <- Expr expr

let function_arity info f =
  match get_approx info f with
  | Top | Values { others = true; _ } -> None
  | Values { known; others = false } -> (
      match
        Var.Set.fold
          (fun g acc ->
            match info.info_defs.(Var.idx g) with
            | Expr (Closure (params, _, _)) -> (
                let n = List.length params in
                match acc with
                | None -> Some (Some n)
                | Some (Some n') when n <> n' -> Some None
                | Some _ -> acc)
            | Expr (Block _) -> acc
            | Expr _ | Phi _ -> assert false)
          known
          None
      with
      | Some v -> v
      | None -> None)
