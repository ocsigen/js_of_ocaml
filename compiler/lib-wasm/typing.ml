(* Wasm_of_ocaml compiler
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
open Global_flow

let debug = Debug.find "typing"

let times = Debug.find "times"

(* Whether the function can be wrapped to unbox its parameters or
   return value. This is only useful if the function is called
   directly somewhere. Closures introduced after the flow analysis (by
   exact call specialization, which updates [info_defs]) are not
   analysed. *)
let unboxing_wrappable global_flow_info fun_info f =
  Call_graph_analysis.wrappable fun_info f
  && Call_graph_analysis.has_direct_calls fun_info f
  && Var.Map.mem f global_flow_info.Global_flow.info_return_vals

let can_unbox_parameters global_flow_info fun_info f =
  (* We can unbox the parameters of a function when all its call sites
     are known, and only this function is called there. Otherwise, the
     function is split into a function called directly, whose
     parameters can be unboxed, and a wrapper called through closures
     which unboxes its arguments. When several functions can be called
     from the same call site, one could enforce somehow that they have
     the same signature. *)
  Call_graph_analysis.direct_calls_only fun_info f
  || unboxing_wrappable global_flow_info fun_info f

let can_unbox_return_value global_flow_info fun_info f =
  (* Unboxing return values can unoptimize a tail call. Since we are
     never unboxing then reboxing a value, this can only happen once
     in a sequence of tail calls, so this is not an issue. But a
     wrapper boxing the return value turns its call to the function
     into a non-tail call, which must not be part of a cycle of tail
     calls. Such a cycle would contain a call through a closure,
     which is an unknown tail call. *)
  Call_graph_analysis.direct_calls_only fun_info f
  || unboxing_wrappable global_flow_info fun_info f
     && not (Call_graph_analysis.has_unknown_tail_calls fun_info f)

module Integer = struct
  type kind =
    | Ref
    | Normalized
    | Unnormalized

  let join r r' =
    match r, r' with
    | Unnormalized, _ | _, Unnormalized -> Unnormalized
    | Ref, Ref -> Ref
    | _ -> Normalized
end

type boxed_number =
  | Int32
  | Int64
  | Nativeint
  | Float
  | Float32

type boxed_status =
  | Boxed
  | Unboxed

module Bigarray = struct
  let make ~kind ~layout : Optimization_hint.Bigarray.t =
    { unsafe = false
    ; kind =
        (match kind with
        | 0 -> Float32
        | 1 -> Float64
        | 2 -> Int8_signed
        | 3 -> Int8_unsigned
        | 4 -> Int16_signed
        | 5 -> Int16_unsigned
        | 6 -> Int32
        | 7 -> Int64
        | 8 -> Int
        | 9 -> Nativeint
        | 10 -> Complex32
        | 11 -> Complex64
        | 12 -> Int8_unsigned
        | 13 -> Float16
        | _ -> assert false)
    ; layout =
        (match layout with
        | 0 -> C
        | 1 -> Fortran
        | _ -> assert false)
    }

  let print f { Optimization_hint.Bigarray.kind; layout; _ } =
    Format.fprintf
      f
      "bigarray{%s,%s}"
      (match kind with
      | Float32 -> "float32"
      | Float32_t -> "float32_t"
      | Float64 -> "float64"
      | Int8_signed -> "sint8"
      | Int8_unsigned -> "uint8"
      | Int16_signed -> "sint16"
      | Int16_unsigned -> "uint16"
      | Int32 -> "int32"
      | Int64 -> "int64"
      | Int -> "int"
      | Nativeint -> "nativeint"
      | Complex32 -> "complex32"
      | Complex64 -> "complex64"
      | Float16 -> "float16")
      (match layout with
      | C -> "C"
      | Fortran -> "Fortran")

  let equal
      { Optimization_hint.Bigarray.unsafe; kind; layout }
      { Optimization_hint.Bigarray.unsafe = unsafe'; kind = kind'; layout = layout' } =
    Bool.equal unsafe unsafe' && phys_equal kind kind' && phys_equal layout layout'
end

type typ =
  | Top
  | Int of Integer.kind
  | Number of boxed_number * boxed_status
  | Tuple of typ array
      (** This value is a block or an integer; if it's an integer, an
          overapproximation of the possible values of each of its
          fields is given by the array of types *)
  | Bigarray of Optimization_hint.Bigarray.t
  | Null
  | Bot

module Domain = struct
  type t = typ

  let rec join t t' =
    match t, t' with
    | Bot, t | t, Bot -> t
    | Int r, Int r' -> Int (Integer.join r r')
    | Number (n, b), Number (n', b') ->
        if Poly.equal n n'
        then
          Number
            ( n
            , match b, b' with
              | Unboxed, _ | _, Unboxed -> Unboxed
              | Boxed, Boxed -> Boxed )
        else Top
    | Tuple t, Tuple t' ->
        let l = Array.length t in
        let l' = Array.length t' in
        Tuple
          (if l = l'
           then Array.map2 ~f:join t t'
           else
             Array.init (max l l') ~f:(fun i ->
                 if i < l then if i < l' then join t.(i) t'.(i) else t.(i) else t'.(i)))
    | (Int _ | Null), Tuple _ -> t'
    | Tuple _, (Int _ | Null) -> t
    | Bigarray b, Bigarray b' when Bigarray.equal b b' -> t
    | Null, Null -> Null
    | Top, _ | _, Top -> Top
    | (Int _ | Number _ | Tuple _ | Bigarray _ | Null), _ -> Top

  let join_set ?(others = false) f s =
    if others then Top else Var.Set.fold (fun x a -> join (f x) a) s Bot

  let rec equal t t' =
    match t, t' with
    | Top, Top | Bot, Bot -> true
    | Int t, Int t' -> Poly.equal t t'
    | Number (t, b), Number (t', b') -> Poly.equal t t' && Poly.equal b b'
    | Tuple t, Tuple t' ->
        Array.length t = Array.length t' && Array.for_all2 ~f:equal t t'
    | Bigarray b, Bigarray b' -> Bigarray.equal b b'
    | Null, Null -> true
    | (Top | Tuple _ | Int _ | Number _ | Bigarray _ | Null | Bot), _ -> false

  let bot = Bot

  let depth_threshold = 4

  let rec depth t =
    match t with
    | Top | Bot | Number _ | Int _ | Bigarray _ | Null -> 0
    | Tuple l -> 1 + Array.fold_left ~f:(fun acc t' -> max (depth t') acc) l ~init:0

  let rec truncate depth t =
    match t with
    | Top | Bot | Number _ | Int _ | Bigarray _ | Null -> t
    | Tuple l ->
        if depth = 0
        then Top
        else Tuple (Array.map ~f:(fun t' -> truncate (depth - 1) t') l)

  let limit t = if depth t > depth_threshold then truncate depth_threshold t else t

  let box t =
    match t with
    | Int _ -> Int Ref
    | Number (n, _) -> Number (n, Boxed)
    | _ -> t

  let rec print f t =
    match t with
    | Top -> Format.fprintf f "top"
    | Bot -> Format.fprintf f "bot"
    | Int k ->
        Format.fprintf
          f
          "int{%s}"
          (match k with
          | Ref -> "ref"
          | Normalized -> "normalized"
          | Unnormalized -> "unnormalized")
    | Number (n, b) ->
        Format.fprintf
          f
          "%s{%s}"
          (match n with
          | Int32 -> "int32"
          | Int64 -> "int64"
          | Nativeint -> "nativeint"
          | Float -> "float"
          | Float32 -> "float32")
          (match b with
          | Boxed -> "boxed"
          | Unboxed -> "unboxed")
    | Bigarray b -> Bigarray.print f b
    | Null -> Format.fprintf f "null"
    | Tuple t ->
        Format.fprintf
          f
          "(%a)"
          (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ",") print)
          (Array.to_list t)
end

(* The arithmetic operations which may overflow: their result is
   normalized when the range analysis proves that they do not *)
let may_overflow_prim = Int_range.may_overflow_prim

let update_deps ~int_range st { blocks; _ } =
  let add_dep st x y = Var.Tbl.set st.deps y (x :: Var.Tbl.get st.deps y) in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Block (_, lst, _, _, _)) ->
              Array.iter ~f:(fun y -> add_dep st x y) lst
          | Let (x, Prim (Extern (name, _), lst))
            when (int_range && may_overflow_prim name)
                 ||
                 match name with
                 | "%int_and"
                 | "%int_or"
                 | "%int_xor"
                 | "caml_ba_get_1"
                 | "caml_ba_get_2"
                 | "caml_ba_get_3"
                 | "caml_ba_get_generic" -> true
                 | _ -> false ->
              (* The return type of these primitives depend on the input type *)
              List.iter
                ~f:(fun p ->
                  match p with
                  | Pc _ -> ()
                  | Pv y -> add_dep st x y)
                lst
          | _ -> ()))
    blocks

let mark_boxed_function_parameters ~global_flow_info ~fun_info { blocks; _ } =
  let boxed_function_parameters = Var.ISet.empty () in
  let set x = Var.ISet.add boxed_function_parameters x in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Closure (params, _, _))
            when not (can_unbox_parameters global_flow_info fun_info x) ->
              List.iter ~f:set params
          | _ -> ()))
    blocks;
  boxed_function_parameters

let repr_to_type ~unboxed (r : Optimization_hint.repr) : typ =
  let b = if unboxed then Unboxed else Boxed in
  match r with
  | Value -> Top
  | Float -> Number (Float, b)
  | Int32 -> Number (Int32, b)
  | Nativeint -> Number (Nativeint, b)
  | Int64 -> Number (Int64, b)
  | Int -> Int Ref

(* Types of function parameters, given by the type checker. The
   parameters of a wrapped function (see [can_unbox_parameters]) are
   put in the second table, with [Top] when there is no hint: the
   wrapper can pass them unboxed. *)
let collect_parameter_type_hints ~global_flow_info ~fun_info { blocks; _ } =
  let hints = Var.Hashtbl.create 16 in
  let wrapper_types = Var.Hashtbl.create 16 in
  Addr.Map.iter
    (fun _ block ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (f, Closure (params, _, (hint, _))) ->
              let wrapped =
                (not (Call_graph_analysis.direct_calls_only fun_info f))
                && can_unbox_parameters global_flow_info fun_info f
              in
              let param_reprs =
                match hint with
                | Some { params = param_reprs; _ }
                  when List.compare_lengths params param_reprs = 0 -> Some param_reprs
                | _ -> None
              in
              if wrapped
              then
                match param_reprs with
                | Some param_reprs ->
                    List.iter2
                      ~f:(fun p r ->
                        Var.Hashtbl.replace wrapper_types p (repr_to_type ~unboxed:true r))
                      params
                      param_reprs
                | None ->
                    List.iter ~f:(fun p -> Var.Hashtbl.replace wrapper_types p Top) params
              else
                Option.iter
                  ~f:(fun param_reprs ->
                    List.iter2
                      ~f:(fun p r ->
                        match repr_to_type ~unboxed:false r with
                        | Top -> ()
                        | t -> Var.Hashtbl.replace hints p t)
                      params
                      param_reprs)
                  param_reprs
          | _ -> ()))
    blocks;
  hints, wrapper_types

type st =
  { global_flow_state : Global_flow.state
  ; global_flow_info : Global_flow.info
  ; boxed_function_parameters : Var.ISet.t
  ; parameter_type_hints : typ Var.Hashtbl.t
  ; wrapper_parameter_types : typ Var.Hashtbl.t
        (** Types of the arguments passed by wrappers *)
  ; fun_info : Call_graph_analysis.t
  ; int_ranges : Int_range.t option
  ; boxed_returns : unit Var.Hashtbl.t
        (** Functions whose return values are boxed (integers are
            tagged): raising functions, which return null to signal an
            exception *)
  }

let rec constant_type (c : constant) =
  match c with
  | Int _ -> Int Normalized
  | Int32 _ -> Number (Int32, Unboxed)
  | Int64 _ -> Number (Int64, Unboxed)
  | NativeInt _ -> Number (Nativeint, Unboxed)
  | Float _ -> Number (Float, Unboxed)
  | Float32 _ -> Number (Float32, Unboxed)
  | Tuple (_, a, _, _) -> Tuple (Array.map ~f:(fun c' -> Domain.box (constant_type c')) a)
  | Null_ -> Null
  | _ -> Top

(* The wasm conversion needed to coerce a value of type [from] into
   representation [into], or [None] if the representations already match or
   no conversion applies. This is the single source of truth for the
   box/unbox/tag/untag/normalize representation lattice; [Lcm] is built on
   top of it rather than re-deriving the same case analysis. *)
let kind_mismatch ~(from : typ) ~(into : typ) =
  match from, into with
  | Number (_, Unboxed), Int (Normalized | Unnormalized)
  | Int (Normalized | Unnormalized), Number (_, Unboxed) -> true
  | Number (n, Unboxed), Number (n', Unboxed) -> not (Poly.equal n n')
  | _ -> false

let conversion ~(from : typ) ~(into : typ) : wasm_conversion option =
  match from, into with
  | Int Unnormalized, Int Normalized -> Some Normalize_int
  | Int (Normalized | Unnormalized), Int (Normalized | Unnormalized) -> None
  (* A number of another kind is expected, on a dead path: the code
     generator uses a dummy value *)
  | _ when kind_mismatch ~from ~into -> None
  | _, Int (Normalized | Unnormalized) -> Some Untag_int
  | ( Int (Normalized | Unnormalized)
    , (Int Ref | Top | Number (_, Boxed) | Tuple _ | Bigarray _ | Null | Bot) ) ->
      Some Tag_int
  | Int Ref, _ -> None
  | Number (_, Unboxed), Number (_, Unboxed) -> None
  | _, Number (n, Unboxed) -> (
      match n with
      | Int32 -> Some Unbox_i32
      | Int64 -> Some Unbox_i64
      | Nativeint -> Some Unbox_nativeint
      | Float -> Some Unbox_f64
      | Float32 -> Some Unbox_f32)
  | Number (n, Unboxed), _ -> (
      match n with
      | Int32 -> Some Box_i32
      | Int64 -> Some Box_i64
      | Nativeint -> Some Box_nativeint
      | Float -> Some Box_f64
      | Float32 -> Some Box_f32)
  | _ -> None

let conversion_type c =
  match c with
  | Unbox_i32 -> Number (Int32, Unboxed)
  | Unbox_i64 -> Number (Int64, Unboxed)
  | Unbox_nativeint -> Number (Nativeint, Unboxed)
  | Unbox_f64 -> Number (Float, Unboxed)
  | Unbox_f32 -> Number (Float32, Unboxed)
  | Box_i32 -> Number (Int32, Boxed)
  | Box_i64 -> Number (Int64, Boxed)
  | Box_nativeint -> Number (Nativeint, Boxed)
  | Box_f64 -> Number (Float, Boxed)
  | Box_f32 -> Number (Float32, Boxed)
  | Untag_int | Normalize_int -> Int Normalized
  | Tag_int -> Int Ref

let arg_type ~approx arg =
  match arg with
  | Pc c -> constant_type c
  | Pv x -> approx x

let bigarray_element_type (kind : Optimization_hint.Bigarray.kind) =
  match kind with
  | Float16 | Float32 | Float64 -> Number (Float, Unboxed)
  | Float32_t -> Number (Float32, Unboxed)
  | Int8_signed | Int8_unsigned | Int16_signed | Int16_unsigned -> Int Normalized
  | Int -> Int Unnormalized
  | Int32 -> Number (Int32, Unboxed)
  | Int64 -> Number (Int64, Unboxed)
  | Nativeint -> Number (Nativeint, Unboxed)
  | Complex32 | Complex64 -> Tuple [| Number (Float, Boxed); Number (Float, Boxed) |]

let bigarray_type ~approx ba =
  match arg_type ~approx ba with
  | Bot -> Bot
  | Bigarray { kind; _ } -> bigarray_element_type kind
  | _ -> Top

type prim_args =
  | Values
  | Typed of typ list
  | Computed of
      (   hint:Optimization_hint.ccall option
       -> info:Global_flow.info
       -> (Code.prim_arg * typ) list
       -> typ list)
  | Any_representation

let primitive_types = String.Hashtbl.create 16

(* The result of a bitwise operation is normalized when its operands are.
   For [land], a non-negative constant operand also clears the bits above
   the 31 low bits; a negative one, such as [-1], keeps them. The result
   of [lsr] is nonnegative, hence normalized, except when the shift amount
   is 0 (modulo 32): a negative integer is then returned with its sign bit
   cleared. *)
let bitwise_type prim ~typ args =
  let normalized t =
    match t with
    | Bot | Int (Ref | Normalized) -> true
    | _ -> false
  in
  let non_negative_constant a =
    match a with
    | Pc (Int c) -> Targetint.(compare c zero) >= 0
    | Pc _ | Pv _ -> false
  in
  match prim with
  | "%int_and" when List.exists ~f:non_negative_constant args -> Some (Int Normalized)
  | "%int_and" | "%int_or" | "%int_xor" -> (
      match List.map ~f:typ args with
      | [ t1; t2 ] when normalized t1 && normalized t2 -> Some (Int Normalized)
      | _ -> Some (Int Unnormalized))
  | "%int_lsr" -> (
      match args with
      | [ _; Pc (Int k) ]
        when Targetint.compare k Targetint.zero > 0
             && Targetint.compare k (Targetint.of_int_exn 32) < 0 -> Some (Int Normalized)
      | _ -> Some (Int Unnormalized))
  | _ -> None

let prim_type ~st ~approx prim hint args =
  match prim with
  | "%int_and" | "%int_or" | "%int_xor" | "%int_lsr" ->
      Option.value
        ~default:Top
        (bitwise_type prim ~typ:(fun x -> arg_type ~approx x) args)
  | "caml_ba_create" -> (
      match args with
      | [ Pc (Int kind); Pc (Int layout); _ ] ->
          Bigarray
            (Bigarray.make
               ~kind:(Targetint.to_int_exn kind)
               ~layout:(Targetint.to_int_exn layout))
      | _ -> Top)
  | "caml_ba_get_1" | "caml_ba_get_2" | "caml_ba_get_3" -> (
      match hint, args with
      | Some (Optimization_hint.Hint_bigarray { kind; _ }), _ ->
          bigarray_element_type kind
      | _, ba :: _ -> bigarray_type ~approx ba
      | _, [] -> Top)
  | "caml_ba_get_generic" -> (
      match args with
      | ba :: Pv indices :: _ -> (
          match st.global_flow_state.defs.(Var.idx indices) with
          | Expr (Block _) -> bigarray_type ~approx ba
          | _ -> Top)
      | [] | [ _ ] | _ :: Pc _ :: _ -> Top)
  | _ -> (
      match String.Hashtbl.find_opt primitive_types prim with
      | Some (_, _, typ) -> typ
      | None -> Top)

(* The primitives which cannot raise an exception *)
let non_raising_primitives = String.Hashtbl.create 16

let reset () =
  String.Hashtbl.reset primitive_types;
  String.Hashtbl.reset non_raising_primitives

let register_prim nm ?(args = Values) ?(kind = `Mutator) ~unbox typ =
  String.Hashtbl.replace primitive_types nm (args, unbox, typ);
  (* The primitives which may raise an exception (bound checks, divisions)
     are mutators *)
  match kind with
  | `Pure | `Mutable -> String.Hashtbl.replace non_raising_primitives nm ()
  | `Mutator -> String.Hashtbl.remove non_raising_primitives nm

(* Whether the execution of an instruction may not proceed to the next
   one: the instruction may raise an exception, or it is a call, which may
   also not return. A conversion placed after such an instruction must not
   be performed before it, unless it cannot fail. A conversion does not
   count: when it is reached, the value has the right representation
   (except for a speculative untagging, which does not fail). *)
let may_raise i =
  match i with
  | Let (_, Apply _) -> true
  | Let (_, Prim (Extern (nm, _), _)) ->
      not (String.Hashtbl.mem non_raising_primitives nm)
  | Let
      ( _
      , ( Prim
            ( ( Vectlength _
              | Array_get _
              | Not
              | IsInt _
              | Eq _
              | Neq _
              | Lt
              | Le
              | Ult
              | Wasm_conversion _ )
            , _ )
        | Block _ | Field _ | Closure _ | Constant _ | Special _ ) )
  | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> false

let prim_sig nm =
  match String.Hashtbl.find_opt primitive_types nm with
  | Some (args, _, typ) -> args, typ
  | None -> Values, Top

let propagate st approx x : Domain.t =
  match st.global_flow_state.defs.(Var.idx x) with
  | Phi { known; others; unit } -> (
      let res =
        match Var.Hashtbl.find_opt st.wrapper_parameter_types x with
        | Some Top | None -> Domain.join_set ~others (fun y -> approx y) known
        | Some t ->
            (* Parameter of a wrapped function with a type hint [t]:
               the type checker guarantees that the values not known
               by the flow analysis, which are passed by the wrapper,
               and the known values of type [Top] have type [t]; the
               wrapper and the direct calls convert them. A known value
               of a conflicting type is not covered by the hint: this
               is the case of the dead code sentinel (an integer),
               passed when no possible callee uses the parameter. The
               parameter is then not unboxed.

               Ignoring the known values of type [Top] makes this
               equation non-monotone. But a type conflicting with the
               hint (which could then go to [Top]) only comes from the
               sentinel, a constant, so this does not prevent the
               analysis from converging. *)
            Var.Set.fold
              (fun y acc ->
                match approx y with
                | Top -> acc
                | ty -> Domain.join ty acc)
              known
              t
      in
      let res = if unit then Domain.join (Int Unnormalized) res else res in
      let res =
        if Var.ISet.mem st.boxed_function_parameters x then Domain.box res else res
      in
      match res with
      | Top -> (
          match Var.Hashtbl.find_opt st.parameter_type_hints x with
          | Some t -> t
          | None -> Top)
      | _ -> res)
  | Expr e -> (
      match e with
      | Constant c -> constant_type c
      | Closure _ -> Top
      | Block (_, lst, _, _, _) ->
          Tuple
            (Array.mapi
               ~f:(fun i y ->
                 match st.global_flow_state.mutable_fields.(Var.idx x) with
                 | All_fields -> Top
                 | Some_fields s when IntSet.mem i s -> Top
                 | Some_fields _ | No_field -> Domain.limit (Domain.box (approx y)))
               lst)
      | Field (_, _, Float) -> Number (Float, Unboxed)
      | Field (_, _, Immediate) | Prim (Array_get Immediate, _) -> Int Ref
      | Field (y, n, Non_float) -> (
          match approx y with
          | Tuple t -> if n < Array.length t then t.(n) else Bot
          | Top -> Top
          | _ -> Bot)
      | Prim
          ( Extern
              (("caml_check_bound" | "caml_check_bound_float" | "caml_check_bound_gen"), _)
          , [ Pv y; _ ] ) -> (
          (* The primitive returns the array, which is a value. It is an
             integer or a number only on a dead path. *)
          match approx y with
          | Int _ | Number _ -> Top
          | (Top | Tuple _ | Bigarray _ | Null | Bot) as t -> t)
      | Prim ((Array_get _ | Extern ("caml_array_unsafe_get", _)), [ Pv y; _ ]) -> (
          (* A constant block can be read as an array: the compiler
             passes the method names of a class to CamlinternalOO as
             constant blocks. The global flow analysis does not track
             constants (their approximation is empty), but their type is
             part of the type of [y]. *)
          match approx y with
          | Tuple t ->
              Domain.box
                (Array.fold_left ~f:(fun acc t -> Domain.join t acc) ~init:Domain.bot t)
          | Bot -> Domain.bot
          | _ -> Top)
      | Prim (Array_get _, _) -> Top
      | Prim ((Vectlength _ | Not | IsInt _ | Eq _ | Neq _ | Lt | Le | Ult), _) ->
          Int Normalized
      | Prim (Wasm_conversion c, _) -> conversion_type c
      | Prim (Extern (prim, hint), args) when may_overflow_prim prim -> (
          (* The range analysis finds the operations which cannot overflow:
             their result is normalized when their operands are, that is,
             unless an operand is itself an unnormalized result. The
             operands of a division are normalized anyway. *)
          let t = prim_type ~st ~approx prim hint args in
          match t, st.int_ranges with
          | Int Unnormalized, Some r
            when Int_range.cannot_overflow r x
                 && ((match prim with
                       | "%int_div" | "%direct_int_div" -> true
                       | _ -> false)
                    || List.for_all
                         ~f:(fun a ->
                           match arg_type ~approx a with
                           | Int Unnormalized -> false
                           | _ -> true)
                         args) -> Int Normalized
          | _ -> t)
      | Prim (Extern (("%int_lsr" as prim), hint), args) -> (
          (* The range analysis only finds a range for the result when the
             shift amount cannot be 0 or the shifted integer is
             nonnegative: the result is then normalized, whatever the
             operands *)
          match prim_type ~st ~approx prim hint args, st.int_ranges with
          | Int Unnormalized, Some r when Int_range.cannot_overflow r x -> Int Normalized
          | t, _ -> t)
      | Prim (Extern (prim, hint), args) -> prim_type ~st ~approx prim hint args
      | Special _ -> Top
      | Apply { f; args; exact } -> (
          (* The function called directly, whose result is not
             converted by a wrapper *)
          let direct_callee =
            if exact
            then
              match Global_flow.get_unique_closure st.global_flow_info ~call:x f with
              | Some (g, _, false) -> Some g
              | Some (_, _, true) | None -> None
            else None
          in
          match
            Global_flow.call_results
              st.global_flow_state
              st.global_flow_info
              ~call:x
              f
              ~nargs:(List.length args)
          with
          | None -> Top
          | Some l ->
              List.fold_left
                ~f:(fun acc (g, params, returned) ->
                  Domain.join
                    acc
                    (let res =
                       Domain.join_set
                         (fun y ->
                           match st.global_flow_state.defs.(Var.idx y) with
                           | Expr
                               (Prim
                                  (Extern ("caml_ba_create", _), [ Pv kind; Pv layout; _ ]))
                             -> (
                               let m =
                                 List.fold_left2
                                   ~f:(fun m p a -> Var.Map.add p a m)
                                   ~init:Var.Map.empty
                                   params
                                   args
                               in
                               try
                                 match
                                   ( st.global_flow_state.defs.(Var.idx
                                                                  (Var.Map.find kind m))
                                   , st.global_flow_state.defs.(Var.idx
                                                                  (Var.Map.find layout m))
                                   )
                                 with
                                 | ( Expr (Constant (Int kind))
                                   , Expr (Constant (Int layout)) ) ->
                                     Bigarray
                                       (Bigarray.make
                                          ~kind:(Targetint.to_int_exn kind)
                                          ~layout:(Targetint.to_int_exn layout))
                                 | _ -> raise Not_found
                               with Not_found -> approx y)
                           | _ -> approx y)
                         returned
                     in
                     if
                       not
                         (can_unbox_return_value st.global_flow_info st.fun_info g
                         && (Call_graph_analysis.direct_calls_only st.fun_info g
                            || Option.equal Var.equal direct_callee (Some g)))
                     then Domain.box res
                     else if Var.Hashtbl.mem st.boxed_returns g
                     then
                       (* Integer return values get tagged; boxed
                          numbers are left to [box_numbers] *)
                       match res with
                       | Int _ -> Domain.box res
                       | Top | Bot | Number _ | Tuple _ | Bigarray _ | Null -> res
                     else res))
                ~init:Bot
                l))

module G = Dgraph.Make_Imperative (Var) (Var.ISet) (Var.Tbl)
module Solver = G.Solver (Domain)

let dependency_graph st =
  let associated_list h x = Var.Hashtbl.find_opt h x |> Option.value ~default:[] in
  { G.domain = st.global_flow_state.vars
  ; G.iter_children =
      (fun f x ->
        List.iter ~f (Var.Tbl.get st.global_flow_state.deps x);
        List.iter
          ~f:(fun g ->
            List.iter ~f (associated_list st.global_flow_state.function_call_sites g))
          (associated_list st.global_flow_state.functions_from_returned_value x))
  }

let solver st g = Solver.f () g (fun v x -> propagate st (Var.Tbl.get v) x)

(* Solve the equations again, after a change of the equations of the
   variables [changed]: only the variables depending on them are
   computed again, the other ones keeping their value in the solution
   [previous]. This gives the same result as solving all equations
   again, since the values of the other variables do not depend on the
   changed equations. *)
let resolve st g ~previous changed =
  let affected = Var.ISet.empty () in
  (* Explicit stack: the dependency chains can be very long *)
  let stack = ref [] in
  let push x =
    if Var.ISet.mem g.G.domain x && not (Var.ISet.mem affected x)
    then (
      Var.ISet.add affected x;
      stack := x :: !stack)
  in
  List.iter ~f:push changed;
  while
    match !stack with
    | [] -> false
    | x :: r ->
        stack := r;
        g.G.iter_children push x;
        true
  do () done;
  let sub =
    { G.domain = affected
    ; G.iter_children =
        (fun f x -> g.G.iter_children (fun y -> if Var.ISet.mem affected y then f y) x)
    }
  in
  let v =
    Solver.f () sub (fun v x ->
        propagate
          st
          (fun y -> Var.Tbl.get (if Var.ISet.mem affected y then v else previous) y)
          x)
  in
  let types = Var.Tbl.make () Bot in
  Var.Tbl.iter (fun x t -> Var.Tbl.set types x t) previous;
  Var.ISet.iter (fun x -> Var.Tbl.set types x (Var.Tbl.get v x)) affected;
  types

let type_specialized_primitive types global_flow_state name args =
  match name with
  | "caml_greaterthan"
  | "caml_greaterequal"
  | "caml_lessthan"
  | "caml_lessequal"
  | "caml_equal"
  | "caml_notequal"
  | "caml_compare" -> (
      match List.map ~f:(arg_type ~approx:(Var.Tbl.get types)) args with
      | [ Int _; Int _ ]
      | [ Number (Int32, _); Number (Int32, _) ]
      | [ Number (Int64, _); Number (Int64, _) ]
      | [ Number (Nativeint, _); Number (Nativeint, _) ]
      | [ Number (Float, _); Number (Float, _) ]
      | [ Number (Float32, _); Number (Float32, _) ] -> true
      | _ -> false)
  | "caml_ba_get_1"
  | "caml_ba_get_2"
  | "caml_ba_get_3"
  | "caml_ba_set_1"
  | "caml_ba_set_2"
  | "caml_ba_set_3" -> (
      match args with
      | Pv x :: _ -> (
          match Var.Tbl.get types x with
          | Bigarray _ -> true
          | _ -> false)
      | _ -> false)
  | "caml_ba_get_generic" | "caml_ba_set_generic" -> (
      match args with
      | Pv x :: Pv indices :: _ -> (
          match Var.Tbl.get types x, global_flow_state.defs.(Var.idx indices) with
          | Bigarray _, Expr (Block _) -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

(* Without the LCM pass ([lazy_boxing] false), we box numbers eagerly if
   the boxed value is ever used: the variable gets a boxed type, and so do
   the values it is computed from (the inputs of a phi, the values returned
   by the function called).

   With the LCM pass ([lazy_boxing] true), numbers are boxed where the boxed
   value is used, and [Lcm] places these conversions. We only record which
   variables are used boxed. Constants are still boxed eagerly, since this
   is free. A phi or a call result keeps a boxed type if it
   is used boxed and one of the values it is computed from is already
   boxed, so as not to unbox a boxed value only to box it again; in the
   case of a call, the function then returns a boxed value. The set of such
   functions is returned. *)
let box_numbers ~lazy_boxing p st types =
  let should_box = Var.ISet.empty () in
  (* With lazy boxing, the unboxed numbers used boxed: all of them
     ([boxed_uses], [unboxed_uses]) and those not examined yet
     ([fresh_uses]). The other variables are of no interest: no variable
     becomes unboxed below. *)
  let boxed_uses = Var.ISet.empty () in
  let unboxed_uses = ref [] in
  let fresh_uses = ref [] in
  let call_results = Var.Hashtbl.create 16 in
  let rec box y =
    if lazy_boxing
    then
      match Var.Tbl.get types y with
      | Number (_, Unboxed) ->
          if not (Var.ISet.mem boxed_uses y)
          then (
            Var.ISet.add boxed_uses y;
            unboxed_uses := y :: !unboxed_uses;
            fresh_uses := y :: !fresh_uses)
      | Number (_, Boxed) | Top | Int _ | Tuple _ | Bigarray _ | Null | Bot -> ()
    else if not (Var.ISet.mem should_box y)
    then (
      Var.ISet.add should_box y;
      let typ = Var.Tbl.get types y in
      (match typ with
      | Number (n, Unboxed) -> Var.Tbl.set types y (Number (n, Boxed))
      | _ -> ());
      match typ with
      | Number (_, Unboxed) | Top -> (
          match st.global_flow_state.defs.(Var.idx y) with
          | Expr (Apply { f; exact; _ }) -> (
              match
                if exact
                then Global_flow.get_unique_closure st.global_flow_info ~call:y f
                else None
              with
              | None | Some (_, _, true) -> ()
              | Some (g, _, false) ->
                  if can_unbox_return_value st.global_flow_info st.fun_info g
                  then
                    let s = Var.Map.find g st.global_flow_info.info_return_vals in
                    Var.Set.iter box s)
          | Expr _ -> ()
          | Phi { known; _ } -> Var.Set.iter box known)
      | Number (_, Boxed) | Int _ | Tuple _ | Bigarray _ | Null | Bot -> ())
  in
  (* A value passed to a variable or parameter which is not unboxed is used
     boxed *)
  let check_param param arg =
    match Var.Tbl.get types param with
    | Number (_, Boxed) | Top -> box arg
    | Number (_, Unboxed) | Int _ | Tuple _ | Bigarray _ | Null | Bot -> ()
  in
  let check_cont (pc', args) =
    let b' = Addr.Map.find pc' p.blocks in
    List.iter2 ~f:check_param b'.params args
  in
  Code.fold_closures
    p
    (fun name_opt _ (pc, _) _ () ->
      let boxed_return =
        match name_opt with
        | None -> false
        | Some g -> (
            (not (can_unbox_return_value st.global_flow_info st.fun_info g))
            || lazy_boxing
               &&
               (* [Domain.join] prefers [Unboxed] over [Boxed], so this only
                  boxes return values when the joined return type is [Top]
                  (when all returns are [Boxed], [box] is a no-op). *)
               let s = Var.Map.find g st.global_flow_info.info_return_vals in
               match
                 Var.Set.fold (fun x t -> Domain.join (Var.Tbl.get types x) t) s Bot
               with
               | Number (_, Boxed) | Top -> true
               | Number (_, Unboxed) | Int _ | Tuple _ | Bigarray _ | Null | Bot -> false)
      in
      traverse
        { fold = Code.fold_children }
        (fun pc () ->
          let b = Addr.Map.find pc p.blocks in
          List.iter
            ~f:(fun i ->
              match i with
              | Let (x, e) -> (
                  match e with
                  | Apply { f; args; exact } -> (
                      match
                        if exact
                        then Global_flow.get_unique_closure st.global_flow_info ~call:x f
                        else None
                      with
                      | None -> List.iter ~f:box args
                      | Some (g, params, cont) ->
                          if
                            (not cont)
                            && can_unbox_return_value st.global_flow_info st.fun_info g
                          then
                            Var.Hashtbl.replace
                              call_results
                              g
                              (x
                              :: (Var.Hashtbl.find_opt call_results g
                                 |> Option.value ~default:[]));
                          if not (can_unbox_parameters st.global_flow_info st.fun_info g)
                          then List.iter ~f:box args
                          else if lazy_boxing
                          then
                            (* With double translation ([cont]), there is
                               one trailing continuation argument. *)
                            let rec check_args params args =
                              match params, args with
                              | p :: params, a :: args ->
                                  check_param p a;
                                  check_args params args
                              | [], [] -> ()
                              | [], [ k ] when cont -> box k
                              | _ -> assert false
                            in
                            check_args params args)
                  | Block (tag, lst, _, _, _) -> if tag <> 254 then Array.iter ~f:box lst
                  | Prim (Extern (s, _), args) ->
                      if
                        not
                          ((String.Hashtbl.mem primitive_types s
                           &&
                           let _, unbox, _ = String.Hashtbl.find primitive_types s in
                           unbox)
                          || type_specialized_primitive types st.global_flow_state s args
                          )
                      then
                        List.iter
                          ~f:(fun a ->
                            match a with
                            | Pv y -> box y
                            | Pc _ -> ())
                          args
                  | Prim ((Eq { int_only = false } | Neq { int_only = false }), args) ->
                      (* Physical comparison: the arguments are compared
                         boxed. With eager boxing, they are thus boxed where
                         they are defined rather than at the comparison,
                         which would allocate fresh boxes. With lazy
                         boxing, they may be boxed at the comparison, but
                         [Lcm] boxes a number at most once per execution of
                         its definition. *)
                      List.iter
                        ~f:(fun a ->
                          match a with
                          | Pv y -> box y
                          | Pc _ -> ())
                        args
                  (* Conversions are only introduced after this analysis *)
                  | Prim
                      ( ( Vectlength _ | Array_get _ | Not | IsInt _
                        | Eq { int_only = true }
                        | Neq { int_only = true }
                        | Lt | Le | Ult | Wasm_conversion _ )
                      , _ )
                  | Field _ | Constant _ | Special _ -> ()
                  | Closure (_, cont, _) ->
                      (* The parameters of the function are passed to the
                         parameters of its entry block *)
                      if lazy_boxing then check_cont cont)
              | Set_field (_, _, (Non_float | Immediate), y) | Array_set (_, _, y) ->
                  box y
              | Assign (x, y) -> if lazy_boxing then check_param x y
              | Offset_ref _ | Set_field (_, _, Float, _) | Event _ -> ())
            b.body;
          match b.branch with
          | Return y -> if boxed_return then box y
          | Branch cont | Poptrap cont -> if lazy_boxing then check_cont cont
          | Cond (_, cont1, cont2) | Pushtrap (cont1, _, cont2) ->
              if lazy_boxing
              then (
                check_cont cont1;
                check_cont cont2)
          | Switch (_, conts) -> if lazy_boxing then Array.iter ~f:check_cont conts
          | Raise _ | Stop -> ())
        pc
        p.blocks
        ())
    ();
  let boxed_returns = Var.ISet.empty () in
  if lazy_boxing
  then (
    let is_boxed x =
      match Var.Tbl.get types x with
      | Number (_, Boxed) -> true
      | Number (_, Unboxed) | Top | Int _ | Tuple _ | Bigarray _ | Null | Bot -> false
    in
    let set_boxed x =
      match Var.Tbl.get types x with
      | Number (n, Unboxed) -> Var.Tbl.set types x (Number (n, Boxed))
      | Number (_, Boxed) | Top | Int _ | Tuple _ | Bigarray _ | Null | Bot -> ()
    in
    (* A variable used boxed becomes boxed when one of the values it is
       computed from is. These values are then used boxed. The variables
       which remain unboxed are examined again whenever a variable becomes
       boxed. *)
    let changed = ref false in
    let undecided y =
      match Var.Tbl.get types y with
      | Number (_, Unboxed) -> (
          match st.global_flow_state.defs.(Var.idx y) with
          | Phi { known; _ } ->
              (not (Var.Set.exists is_boxed known))
              ||
              (set_boxed y;
               changed := true;
               Var.Set.iter box known;
               false)
          | Expr (Apply { f; exact; _ }) -> (
              match
                if exact
                then Global_flow.get_unique_closure st.global_flow_info ~call:y f
                else None
              with
              | Some (g, _, false)
                when can_unbox_return_value st.global_flow_info st.fun_info g ->
                  let s = Var.Map.find g st.global_flow_info.info_return_vals in
                  Var.ISet.mem boxed_returns g
                  || (not (Var.Set.exists is_boxed s))
                  ||
                  (Var.ISet.add boxed_returns g;
                   changed := true;
                   List.iter
                     ~f:set_boxed
                     (Var.Hashtbl.find_opt call_results g |> Option.value ~default:[]);
                   Var.Set.iter box s;
                   false)
              | Some _ | None -> false)
          | Expr _ -> false)
      | Number (_, Boxed) | Top | Int _ | Tuple _ | Bigarray _ | Null | Bot -> false
    in
    let rec propagate l =
      let l = List.rev_append !fresh_uses l in
      fresh_uses := [];
      changed := false;
      let l = List.filter ~f:undecided l in
      if !changed then propagate l
    in
    propagate [];
    (* Boxing a constant is free (it is a static value), so constants used
        boxed are boxed eagerly; this is done last, so that a boxed constant
        does not force a phi to be boxed. *)
    List.iter
      ~f:(fun y ->
        match Var.Tbl.get types y with
        | Number (_, Unboxed) -> (
            match st.global_flow_state.defs.(Var.idx y) with
            | Expr (Constant _) -> set_boxed y
            | Expr _ | Phi _ -> ())
        | Number (_, Boxed) | Top | Int _ | Tuple _ | Bigarray _ | Null | Bot -> ())
      !unboxed_uses);
  boxed_returns

let print_opt types global_flow_state f e =
  match e with
  | Prim (Extern (name, _), args)
    when type_specialized_primitive types global_flow_state name args ->
      Format.fprintf f " OPT"
  | _ -> ()

type t =
  { types : typ Var.Tbl.t
  ; return_types : typ Var.Hashtbl.t
  ; extra_types : typ Var.Hashtbl.t
  }

(* A parameter of unknown type which a function untags on every path from
   its entry, and does not use otherwise, can be passed untagged: the
   callers then perform the untagging, and can share it between several
   calls with the same argument. This is only possible when all the call
   sites of the function are known. The untagging must not fail on more
   executions: it must be performed at each call anyway. Unless the
   parameter is known to be an integer, it must also be reached from the
   entry without executing an instruction which may raise an exception or
   not return, such as a call ([may_raise]): the type of a parameter of
   type [Top] is only known when the untagging is reached (with GADTs, a
   previous call may raise when the parameter has another type). *)
let untagged_parameters ~global_flow_info ~fun_info p types =
  let is_candidate x =
    match Var.Tbl.get types x with
    | Top | Int Ref -> true
    | Int (Normalized | Unnormalized) | Number _ | Tuple _ | Bigarray _ | Null | Bot ->
        false
  in
  let is_safe x =
    match Var.Tbl.get types x with
    | Int Ref -> true
    | Top | Int _ | Number _ | Tuple _ | Bigarray _ | Null | Bot -> false
  in
  let int_uses = Var.Hashtbl.create 16 in
  let early_int_uses = Var.Hashtbl.create 16 in
  let other_uses = Var.Hashtbl.create 16 in
  let raising_blocks = Addr.Hashtbl.create 16 in
  let add_use tbl y pc =
    Var.Hashtbl.replace
      tbl
      y
      (Addr.Set.add
         pc
         (Var.Hashtbl.find_opt tbl y |> Option.value ~default:Addr.Set.empty))
  in
  let int_args i =
    let vars args =
      List.filter_map
        ~f:(fun a ->
          match a with
          | Pv y -> Some y
          | Pc _ -> None)
        args
    in
    match i with
    | Let (_, Prim ((Lt | Le | Ult), args)) -> vars args
    | Let
        ( _
        , Prim
            ( Extern
                ( ( "%int_add"
                  | "%int_sub"
                  | "%int_mul"
                  | "%direct_int_mul"
                  | "%int_neg"
                  | "%int_div"
                  | "%direct_int_div"
                  | "%int_mod"
                  | "%direct_int_mod"
                  | "%int_and"
                  | "%int_or"
                  | "%int_xor"
                  | "%int_lsl"
                  | "%int_lsr"
                  | "%int_asr" )
                , _ )
            , args ) ) -> vars args
    | Let (_, Prim ((Array_get _ | Extern ("caml_array_unsafe_get", _)), [ _; Pv y ])) ->
        [ y ]
    | Let
        ( _
        , Prim
            ( Extern
                ( ("caml_check_bound" | "caml_check_bound_gen" | "caml_check_bound_float")
                , _ )
            , [ _; Pv y ] ) ) -> [ y ]
    | _ -> []
  in
  Addr.Map.iter
    (fun pc block ->
      let raised = ref false in
      List.iter
        ~f:(fun i ->
          let l = int_args i in
          (if List.is_empty l
           then
             Freevars.iter_instr_free_vars
               (fun y -> Var.Hashtbl.replace other_uses y ())
               i
           else
             let occurrences = ref [] in
             Freevars.iter_instr_free_vars (fun y -> occurrences := y :: !occurrences) i;
             let count y l =
               List.fold_left
                 ~f:(fun n y' -> if Var.equal y y' then n + 1 else n)
                 ~init:0
                 l
             in
             List.iter
               ~f:(fun y ->
                 if count y l = count y !occurrences
                 then (
                   add_use int_uses y pc;
                   if not !raised then add_use early_int_uses y pc)
                 else Var.Hashtbl.replace other_uses y ())
               !occurrences);
          (match i with
          | Let (_, Closure (_, (_, args), _)) ->
              List.iter ~f:(fun y -> Var.Hashtbl.replace other_uses y ()) args
          | _ -> ());
          if may_raise i then raised := true)
        block.body;
      if !raised then Addr.Hashtbl.replace raising_blocks pc ();
      Freevars.iter_last_free_var
        (fun y -> Var.Hashtbl.replace other_uses y ())
        block.branch)
    p.blocks;
  let graphs = Addr.Hashtbl.create 16 in
  let graph pc =
    match Addr.Hashtbl.find_opt graphs pc with
    | Some g -> g
    | None ->
        let blocks =
          Code.traverse
            { fold = Code.fold_children }
            (fun pc s -> Addr.Set.add pc s)
            pc
            p.blocks
            Addr.Set.empty
        in
        let preds = Addr.Hashtbl.create 16 in
        let succ_count = Addr.Hashtbl.create 16 in
        Addr.Set.iter
          (fun pc ->
            let succs = Code.fold_children p.blocks pc Addr.Set.add Addr.Set.empty in
            Addr.Hashtbl.replace succ_count pc (Addr.Set.cardinal succs);
            Addr.Set.iter
              (fun pc' ->
                Addr.Hashtbl.replace
                  preds
                  pc'
                  (pc :: (Addr.Hashtbl.find_opt preds pc' |> Option.value ~default:[])))
              succs)
          blocks;
        let g = blocks, preds, succ_count in
        Addr.Hashtbl.add graphs pc g;
        g
  in
  let always_reaches ~through_raise pc used =
    let blocks, preds, succ_count = graph pc in
    Addr.Set.subset used blocks
    &&
    let reaches = Addr.Hashtbl.create 16 in
    let remaining = Addr.Hashtbl.create 16 in
    let queue = Queue.create () in
    Addr.Set.iter
      (fun pc ->
        Addr.Hashtbl.replace reaches pc ();
        Queue.push pc queue)
      used;
    while not (Queue.is_empty queue) do
      List.iter
        ~f:(fun pc' ->
          if
            not
              (Addr.Hashtbl.mem reaches pc'
              || ((not through_raise) && Addr.Hashtbl.mem raising_blocks pc'))
          then
            let n =
              (match Addr.Hashtbl.find_opt remaining pc' with
                | Some n -> n
                | None -> Addr.Hashtbl.find succ_count pc')
              - 1
            in
            if n = 0
            then (
              Addr.Hashtbl.replace reaches pc' ();
              Queue.push pc' queue)
            else Addr.Hashtbl.replace remaining pc' n)
        (Addr.Hashtbl.find_opt preds (Queue.pop queue) |> Option.value ~default:[])
    done;
    Addr.Hashtbl.mem reaches pc
  in
  Code.fold_closures
    p
    (fun name_opt params (pc, _) _ () ->
      match name_opt with
      | Some f when can_unbox_parameters global_flow_info fun_info f ->
          List.iter
            ~f:(fun x ->
              if
                is_candidate x
                && (not (Var.Hashtbl.mem other_uses x))
                && Var.Hashtbl.mem int_uses x
              then
                let through_raise = is_safe x in
                let used =
                  Var.Hashtbl.find_opt
                    (if through_raise then int_uses else early_int_uses)
                    x
                  |> Option.value ~default:Addr.Set.empty
                in
                if always_reaches ~through_raise pc used
                then Var.Tbl.set types x (Int Normalized))
            params
      | Some _ | None -> ())
    ()

type conversion =
  | Untag
  | Unbox of boxed_number

let unboxed_parameters ~global_flow_info ~fun_info p types =
  let is_candidate x conv =
    match Var.Tbl.get types x, conv with
    | (Top | Int Ref), Untag -> true
    | Top, Unbox _ -> true
    | Number (k, Boxed), Unbox k' -> Poly.equal k k'
    | (Int _ | Number _ | Tuple _ | Bigarray _ | Null | Bot), _ -> false
  in
  let is_safe x =
    match Var.Tbl.get types x with
    | Int Ref | Number (_, Boxed) -> true
    | Top | Int _ | Number _ | Tuple _ | Bigarray _ | Null | Bot -> false
  in
  let uses i =
    let vars conv args =
      List.filter_map
        ~f:(fun a ->
          match a with
          | Pv y -> Some (y, `Conv conv)
          | Pc _ -> None)
        args
    in
    match i with
    | Let (_, Prim ((Lt | Le | Ult), args)) -> vars Untag args
    | Let
        ( _
        , Prim
            ( Extern
                ( ( "%int_add"
                  | "%int_sub"
                  | "%int_mul"
                  | "%direct_int_mul"
                  | "%int_neg"
                  | "%int_div"
                  | "%direct_int_div"
                  | "%int_mod"
                  | "%direct_int_mod"
                  | "%int_and"
                  | "%int_or"
                  | "%int_xor"
                  | "%int_lsl"
                  | "%int_lsr"
                  | "%int_asr" )
                , _ )
            , args ) ) -> vars Untag args
    | Let (_, Prim ((Array_get _ | Extern ("caml_array_unsafe_get", _)), [ _; Pv y ])) ->
        [ y, `Conv Untag ]
    | Let
        ( _
        , Prim
            ( Extern
                ( ("caml_check_bound" | "caml_check_bound_gen" | "caml_check_bound_float")
                , _ )
            , [ _; Pv y ] ) ) -> [ y, `Conv Untag ]
    | Let (_, Prim (Extern (name, _), args)) -> (
        match prim_sig name with
        | Typed arg_types, _ when List.compare_lengths arg_types args = 0 ->
            List.concat
              (List.map2
                 ~f:(fun a t ->
                   match a, t with
                   | Pv y, Number (k, Unboxed) -> [ y, `Conv (Unbox k) ]
                   | _ -> [])
                 args
                 arg_types)
        | _ -> [])
    | Let (x, Apply { f; args; exact = true }) -> (
        match Global_flow.get_unique_closure global_flow_info ~call:x f with
        | Some (g, params, false)
          when can_unbox_parameters global_flow_info fun_info g
               && List.compare_lengths args params = 0 ->
            List.map2 ~f:(fun a q -> a, `Param q) args params
        | Some _ | None -> [])
    | _ -> []
  in
  let params = Var.Hashtbl.create 16 in
  Code.fold_closures
    p
    (fun name_opt l (pc, _) _ () ->
      match name_opt with
      | Some f when can_unbox_parameters global_flow_info fun_info f ->
          List.iter
            ~f:(fun x ->
              match Var.Tbl.get types x with
              | Top | Int Ref | Number (_, Boxed) -> Var.Hashtbl.replace params x pc
              | Int _ | Number (_, Unboxed) | Tuple _ | Bigarray _ | Null | Bot -> ())
            l
      | Some _ | None -> ())
    ();
  let param_uses = Var.Hashtbl.create 16 in
  let other_uses = Var.Hashtbl.create 16 in
  let other_use y =
    if Var.Hashtbl.mem params y then Var.Hashtbl.replace other_uses y ()
  in
  let raising_blocks = Addr.Hashtbl.create 16 in
  if Var.Hashtbl.length params > 0
  then
    Addr.Map.iter
      (fun pc block ->
        let raised = ref false in
        List.iter
          ~f:(fun i ->
            let occurrences = ref [] in
            Freevars.iter_instr_free_vars
              (fun y -> if Var.Hashtbl.mem params y then occurrences := y :: !occurrences)
              i;
            (match i with
            | Let (_, Closure (_, (_, args), _)) -> List.iter ~f:other_use args
            | _ -> ());
            (match !occurrences with
            | [] -> ()
            | _ :: _ ->
                let l = uses i in
                List.iter
                  ~f:(fun y ->
                    let n =
                      List.length (List.filter ~f:(fun y' -> Var.equal y y') !occurrences)
                    in
                    let us =
                      List.filter_map
                        ~f:(fun (y', u) -> if Var.equal y y' then Some u else None)
                        l
                    in
                    if List.compare_length_with us ~len:n <> 0
                    then Var.Hashtbl.replace other_uses y ()
                    else
                      Var.Hashtbl.replace
                        param_uses
                        y
                        ((pc, not !raised, us)
                        :: (Var.Hashtbl.find_opt param_uses y |> Option.value ~default:[])
                        ))
                  (List.sort_uniq ~cmp:Var.compare !occurrences));
            if may_raise i then raised := true)
          block.body;
        if !raised then Addr.Hashtbl.replace raising_blocks pc ();
        Freevars.iter_last_free_var other_use block.branch)
      p.blocks;
  let candidates =
    Var.Hashtbl.fold
      (fun x pc l ->
        if (not (Var.Hashtbl.mem other_uses x)) && Var.Hashtbl.mem param_uses x
        then (x, pc) :: l
        else l)
      params
      []
  in
  let conversion u =
    match u with
    | `Conv conv -> Some conv
    | `Param q -> (
        match Var.Tbl.get types q with
        | Number (k, Unboxed) -> Some (Unbox k)
        | Int (Normalized | Unnormalized) -> Some Untag
        | Top | Int Ref | Number (_, Boxed) | Tuple _ | Bigarray _ | Null | Bot -> None)
  in
  let graphs = Addr.Hashtbl.create 16 in
  let graph pc =
    match Addr.Hashtbl.find_opt graphs pc with
    | Some g -> g
    | None ->
        let blocks =
          Code.traverse
            { fold = Code.fold_children }
            (fun pc s -> Addr.Set.add pc s)
            pc
            p.blocks
            Addr.Set.empty
        in
        let preds = Addr.Hashtbl.create 16 in
        let succ_count = Addr.Hashtbl.create 16 in
        Addr.Set.iter
          (fun pc ->
            let succs = Code.fold_children p.blocks pc Addr.Set.add Addr.Set.empty in
            Addr.Hashtbl.replace succ_count pc (Addr.Set.cardinal succs);
            Addr.Set.iter
              (fun pc' ->
                Addr.Hashtbl.replace
                  preds
                  pc'
                  (pc :: (Addr.Hashtbl.find_opt preds pc' |> Option.value ~default:[])))
              succs)
          blocks;
        let g = blocks, preds, succ_count in
        Addr.Hashtbl.add graphs pc g;
        g
  in
  let always_reaches ~through_raise pc used =
    let blocks, preds, succ_count = graph pc in
    Addr.Set.subset used blocks
    &&
    let reaches = Addr.Hashtbl.create 16 in
    let remaining = Addr.Hashtbl.create 16 in
    let queue = Queue.create () in
    Addr.Set.iter
      (fun pc ->
        Addr.Hashtbl.replace reaches pc ();
        Queue.push pc queue)
      used;
    while not (Queue.is_empty queue) do
      List.iter
        ~f:(fun pc' ->
          if
            not
              (Addr.Hashtbl.mem reaches pc'
              || ((not through_raise) && Addr.Hashtbl.mem raising_blocks pc'))
          then
            let n =
              (match Addr.Hashtbl.find_opt remaining pc' with
                | Some n -> n
                | None -> Addr.Hashtbl.find succ_count pc')
              - 1
            in
            if n = 0
            then (
              Addr.Hashtbl.replace reaches pc' ();
              Queue.push pc' queue)
            else Addr.Hashtbl.replace remaining pc' n)
        (Addr.Hashtbl.find_opt preds (Queue.pop queue) |> Option.value ~default:[])
    done;
    Addr.Hashtbl.mem reaches pc
  in
  let rec iterate candidates =
    let progress = ref false in
    let pending =
      List.filter
        ~f:(fun (x, pc) ->
          let convs =
            List.map
              ~f:(fun (_, _, us) -> List.map ~f:conversion us)
              (Var.Hashtbl.find param_uses x)
            |> List.concat
          in
          if List.exists ~f:Option.is_none convs
          then true
          else (
            (match List.filter_map ~f:Fun.id convs with
            | conv :: rem
              when List.for_all ~f:(fun c -> Poly.equal c conv) rem
                   && is_candidate x conv
                   &&
                   let through_raise = is_safe x in
                   always_reaches
                     ~through_raise
                     pc
                     (List.fold_left
                        ~f:(fun s (pc, early, _) ->
                          if early || through_raise then Addr.Set.add pc s else s)
                        ~init:Addr.Set.empty
                        (Var.Hashtbl.find param_uses x)) ->
                progress := true;
                Var.Tbl.set
                  types
                  x
                  (match conv with
                  | Untag -> Int Normalized
                  | Unbox k -> Number (k, Unboxed))
            | _ -> ());
            false))
        candidates
    in
    if !progress then iterate pending
  in
  iterate candidates

(* Complete the analysis from the solution [solution] of the
   equations, which is not modified *)
let analyze st ~deadcode_sentinel p solution =
  let { global_flow_info; fun_info; _ } = st in
  let types = Var.Tbl.make () Bot in
  Var.Tbl.iter (fun x t -> Var.Tbl.set types x t) solution;
  Var.Tbl.set types deadcode_sentinel (Int Normalized);
  if Config.Flag.lcm ()
  then (
    untagged_parameters ~global_flow_info ~fun_info p types;
    unboxed_parameters ~global_flow_info ~fun_info p types);
  let lazy_boxed_returns = box_numbers ~lazy_boxing:(Config.Flag.lcm ()) p st types in
  let return_types = Var.Hashtbl.create 128 in
  Code.fold_closures
    p
    (fun name_opt _ _ _ () ->
      Option.iter
        ~f:(fun f ->
          if can_unbox_return_value global_flow_info fun_info f
          then
            let s = Var.Map.find f global_flow_info.info_return_vals in
            let t = Var.Set.fold (fun x t -> Domain.join (Var.Tbl.get types x) t) s Bot in
            Var.Hashtbl.replace
              return_types
              f
              (if Var.Hashtbl.mem st.boxed_returns f || Var.ISet.mem lazy_boxed_returns f
               then Domain.box t
               else t))
        name_opt)
    ();
  { types; return_types; extra_types = Var.Hashtbl.create 128 }

let return_type info f =
  Var.Hashtbl.find_opt info.return_types f |> Option.value ~default:Top

let f
    ~global_flow_state
    ~global_flow_info
    ~fun_info
    ~deadcode_sentinel
    ~int_ranges
    ~raising_functions
    p =
  let t = Timer.make () in
  update_deps ~int_range:(Option.is_some int_ranges) global_flow_state p;
  let boxed_function_parameters =
    mark_boxed_function_parameters ~global_flow_info ~fun_info p
  in
  let parameter_type_hints, wrapper_parameter_types =
    collect_parameter_type_hints ~global_flow_info ~fun_info p
  in
  let st =
    { global_flow_state
    ; global_flow_info
    ; boxed_function_parameters
    ; parameter_type_hints
    ; wrapper_parameter_types
    ; fun_info
    ; int_ranges
    ; boxed_returns = Var.Hashtbl.create 1
    }
  in
  let g = dependency_graph st in
  let solution = solver st g in
  let info = analyze st ~deadcode_sentinel p solution in
  let raising = raising_functions info in
  (* Raising functions return null to signal an exception, so their
     return values must be references. Integers are cheap to tag: if
     some raising functions return untagged integers, the analysis is
     run again with the integer return values of the raising
     functions tagged (see [boxed_returns]). Their callers get tagged
     results as well, so that tail calls between raising functions
     are preserved. This can change the representation of other
     integer variables, but the raising functions remain the same:
     whether a function can raise does not depend on types, and the
     only type condition, that the return value is not an unboxed
     number, still holds since the representation of numbers does not
     depend on that of integers (the return types of raising
     functions are boxed anyway, see [analyze]). *)
  let info =
    if
      Var.Hashtbl.fold
        (fun f () b ->
          b
          ||
          match return_type info f with
          | Int (Normalized | Unnormalized) -> true
          | _ -> false)
        raising
        false
    then (
      let st = { st with boxed_returns = raising } in
      (* The changed equations are those of the calls to these
         functions (as defined in the flow analysis, which can differ
         from the program after exact call specialization) *)
      let changed = ref [] in
      Var.ISet.iter
        (fun x ->
          match global_flow_state.defs.(Var.idx x) with
          | Expr (Apply { f; _ }) -> (
              match Var.Tbl.get global_flow_info.info_approximation f with
              | Values { known; _ }
                when Var.Set.exists
                       (fun g ->
                         Var.Hashtbl.mem raising g
                         || Var.Hashtbl.mem
                              raising
                              (fst
                                 (Global_flow.called_version global_flow_info ~call:x g)))
                       known -> changed := x :: !changed
              | Values _ | Top -> ())
          | Expr _ | Phi _ -> ())
        global_flow_state.vars;
      analyze st ~deadcode_sentinel p (resolve st g ~previous:solution !changed))
    else info
  in
  if times () then Format.eprintf "  type analysis: %a@." Timer.print t;
  if debug ()
  then (
    Var.ISet.iter
      (fun x ->
        match global_flow_state.defs.(Var.idx x) with
        | Expr _ -> ()
        | Phi _ ->
            let t = Var.Tbl.get info.types x in
            if not (Domain.equal t Top)
            then Format.eprintf "%a: %a@." Var.print x Domain.print t)
      global_flow_state.vars;
    Print.program
      Format.err_formatter
      (fun _ i ->
        match i with
        | Instr (Let (x, e)) ->
            Format.asprintf
              "{%a}%a"
              Domain.print
              (Var.Tbl.get info.types x)
              (print_opt info.types global_flow_state)
              e
        | _ -> "")
      p);
  info, raising

let var_type info x =
  let idx = Var.idx x in
  if idx < Var.Tbl.length info.types
  then Var.Tbl.get info.types x
  else Var.Hashtbl.find_opt info.extra_types x |> Option.value ~default:Top

let prim_result_type info prim args =
  match
    bitwise_type
      prim
      ~typ:(fun a ->
        match a with
        | Pv x -> var_type info x
        | Pc c -> constant_type c)
      args
  with
  | Some t -> t
  | None -> snd (prim_sig prim)

let set_var_type info x t =
  let idx = Var.idx x in
  if idx < Var.Tbl.length info.types
  then Var.Tbl.set info.types x t
  else Var.Hashtbl.replace info.extra_types x t

let is_unboxed t =
  match t with
  | Int (Normalized | Unnormalized) | Number (_, Unboxed) -> true
  | Int Ref | Number (_, Boxed) | Top | Bot | Tuple _ | Bigarray _ | Null -> false

let join = Domain.join
