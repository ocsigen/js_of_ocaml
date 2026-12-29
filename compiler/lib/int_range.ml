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

(* Integer range analysis.

   We compute an interval for each integer variable, to find the
   arithmetic operations which cannot overflow: the result of such an
   operation is normalized when its operands are, so no normalization is
   needed before the uses of the value which require it (comparisons,
   array indices, divisions, ...). A range is only computed when no
   overflow can occur; otherwise the value is [Top].

   Each variable has a single range, but the operands of an expression
   are refined by the facts known where the expression is evaluated: the
   conditions of the branches that dominate it, and the bound checks
   performed before it. The arguments of a branch are refined by the
   condition of the branch as well, and an argument computed by an
   arithmetic operation is evaluated again with its operands refined.
   This deals with the counter of a [for] loop, which is incremented
   before the exit test [i <> hi] of the loop.

   A widening at loop headers and at the other points where cycles of
   dependencies can occur ensures termination. It uses as thresholds the
   bounds of the facts known on the edges leading to a loop header, so that
   a loop counter reaches the bound of its loop in one step. A narrowing
   phase then recovers some of the precision lost. *)

open! Stdlib
open Code

let debug = Debug.find "int-range"

let times = Debug.find "times"

type range =
  | Bot
  | Range of int64 * int64  (** An integer within these bounds *)
  | Tuple of range array * int
      (** A block, with the ranges of its fields and a lower bound on its
          length. When blocks of different lengths are joined, we keep the
          fields of the longest one. *)
  | Top  (** Unknown, possibly not an integer *)

type bound =
  | B_var of Var.t
  | B_const of int64

(* A fact about the value of a variable *)
type constr =
  | Lt of bound
  | Le of bound
  | Gt of bound
  | Ge of bound
  | Eq of bound
  | Ne of bound
  | Ult of bound
  | Within of int64 * int64
  | In_bounds of Var.t  (** A valid index of this array or string *)
  | Min_length of int64
      (** An array or string of at least this length: an access with a
          constant index was checked *)

(* The facts known at a program point *)
type env =
  { facts : constr list Var.Map.t
  ; same : Var.t list Var.Map.t
        (** The variables which have facts, given by their representative
            (see [compute_reps]), when several variables have this
            representative *)
  ; offsets : (Var.t * int64) list Var.Map.t
        (** The variables [j] computed as [y + k] which have facts, given by
            the representative of [y], see [shifted_facts] *)
  }

let empty_env = { facts = Var.Map.empty; same = Var.Map.empty; offsets = Var.Map.empty }

type def =
  | Expr_def of expr * env  (** The facts known where the expression is evaluated *)
  | Param_def of (Var.t * env) list
      (** A block parameter: the arguments passed to it, with the facts
          known on the corresponding edge *)
  | Other

type t =
  { min_t : int64
  ; max_t : int64
  ; ranges : range Var.Tbl.t
  ; defs : def array
  ; def_block : Addr.t array
        (** The block defining each variable, [-1] for a closure parameter,
            [-2] if unknown *)
  ; dom_intervals : (Addr.t * int * int) Addr.Hashtbl.t
        (** For each block, its closure and its preorder and postorder numbers in
            the dominator tree of the closure *)
  ; global_flow : (Global_flow.state * Global_flow.info) option
        (** No flow information in fast mode *)
  ; fast : bool
        (** A single pass over the variables, without fixpoint: the range of
            a variable which is read before being computed is unknown *)
  ; wild : bool
        (** In JavaScript, a value of type [int] which was not computed by
            the generated code (the result of an external function, a
            field of a value coming from JavaScript) is a number which may
            be outside the range of integers; see [normalized] *)
  ; integer_params : BitSet.t
        (** The block parameters which only receive integers computed by
            the generated code, see [normalized] *)
  ; incremented : BitSet.t
        (** The blocks whose first field may be modified by an [Offset_ref]:
            the global flow analysis does not consider this as a mutation,
            since the field remains an integer *)
  ; reps : int array
        (** The index of the representative of the variables with the same
            value, see [compute_reps], or [-1] if not computed yet *)
  ; lengths : Var.t list Var.Hashtbl.t
        (** The variables holding the length of an array, string or bigarray,
            given by its representative (one per value number) *)
  ; shared : BitSet.t  (** The representatives of several variables *)
  ; counters : counter option Var.Hashtbl.t  (** See [counter_candidates] *)
  ; decreasing_counters : ((Var.t * env) list * constr list) Var.Hashtbl.t
        (** See [decreasing_counter_candidates] *)
  }

(* The part of the bounds of a loop counter which does not depend on the
   ranges, see [counter_candidates] *)
and counter =
  { dir : [ `Up | `Down ]
  ; initial : (Var.t * env) list  (** The arguments which are not a step of the counter *)
  ; candidates : (Var.t * int64) list
        (** The possible bounds [hi], with the offset [c] such that the
            counter remains at most (or at least) [hi + c] *)
  }

let int_constant c = Targetint.to_int64 c

let rec range_equal r r' =
  match r, r' with
  | Bot, Bot | Top, Top -> true
  | Range (l, h), Range (l', h') -> Int64.(l = l' && h = h')
  | Tuple (t, m), Tuple (t', m') ->
      m = m' && Array.length t = Array.length t' && Array.for_all2 ~f:range_equal t t'
  | (Bot | Top | Range _ | Tuple _), _ -> false

(* Combine the fields of two tuples, which may have different lengths *)
let map2_fields f t t' =
  let l = Array.length t in
  let l' = Array.length t' in
  Array.init (max l l') ~f:(fun i ->
      if i < l then if i < l' then f t.(i) t'.(i) else t.(i) else t'.(i))

let rec join r r' =
  match r, r' with
  | Bot, r | r, Bot -> r
  | Range (l, h), Range (l', h') -> Range (Int64.min l l', Int64.max h h')
  | Tuple (t, m), Tuple (t', m') -> Tuple (map2_fields join t t', min m m')
  | (Top | Range _ | Tuple _), _ -> Top

(* Only used to refine a range which [r'] is known to over-approximate, or
   the other way around: when the two are not comparable, we keep [r'] *)
let rec meet r r' =
  match r, r' with
  | Bot, _ | _, Bot -> Bot
  | (Top, Range (l, h) | Range (l, h), Top) when Int64.(l > h) ->
      (* An unsatisfiable constraint, such as [x > max_int] *)
      Bot
  | Top, r | r, Top -> r
  | Range (l, h), Range (l', h') ->
      let l = Int64.max l l' in
      let h = Int64.min h h' in
      if Int64.(l > h) then Bot else Range (l, h)
  | Tuple (t, m), Tuple (t', m') when Array.length t = Array.length t' ->
      Tuple (Array.map2 ~f:meet t t', max m m')
  | (Range _ | Tuple _), _ -> r'

(* An upper bound on the length of arrays and strings. The length of a byte
   sequence is a nonnegative integer which fits in an [i32] (see
   [caml_create_bytes]). *)
let max_length st = Int64.min st.max_t 0x7fffffffL

(* An upper bound on the length of arrays: as in OCaml, the runtime limits
   them to [Max_wosize = 2^28 - 1] elements (see [caml_make_vect] and
   [caml_check_array_length]). This leaves room below [max_int] with 31-bit
   integers, so that [i + k] does not overflow for a small [k] when [i] is
   at most an array length. The JavaScript runtime allows [2^29 - 1]
   elements ([caml_max_array_length]), with 32-bit integers. *)
let max_array_length st =
  Int64.min
    st.max_t
    (match Config.target () with
    | `Wasm -> 0xfffffffL
    | `JavaScript -> 0x1fffffffL)

(* A range, or [Top] if the operation may have overflowed *)
let norm st l h = if Int64.(l < st.min_t || h > st.max_t) then Top else Range (l, h)

let rec print_range f r =
  match r with
  | Bot -> Format.fprintf f "bot"
  | Top -> Format.fprintf f "top"
  | Range (l, h) -> Format.fprintf f "[%Ld, %Ld]" l h
  | Tuple (t, _) ->
      Format.fprintf
        f
        "(%a)"
        (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ",") print_range)
        (Array.to_list t)

let get st x = Var.Tbl.get st.ranges x

(* See [compute_reps] *)
let rep st x =
  let i = Var.idx x in
  if i < Array.length st.reps && st.reps.(i) >= 0 then Var.of_idx st.reps.(i) else x

(* Whether the value of [x] is computed without overflow *)
let cannot_overflow st x =
  Var.idx x < Var.Tbl.length st.ranges
  &&
  match Var.Tbl.get st.ranges x with
  | Range _ -> true
  | Bot | Top | Tuple _ -> false

(* Some variables are created after the global flow analysis *)
let gf_def st x =
  match st.global_flow with
  | Some (state, _) when Var.idx x < Array.length state.defs -> state.defs.(Var.idx x)
  | Some _ | None ->
      Global_flow.Phi { known = Var.Set.empty; others = true; unit = false }

let gf_approx st x : Global_flow.approx =
  match st.global_flow with
  | Some (_, info) when Var.idx x < Var.Tbl.length info.info_approximation ->
      Var.Tbl.get info.info_approximation x
  | Some _ | None -> Top

(* The arithmetic operations which may overflow: [arith_prim] only returns
   a range for them when they do not ([norm], or an exact result) *)
let may_overflow_prim name =
  match name with
  | "%int_add"
  | "%int_sub"
  | "%int_neg"
  | "%int_mul"
  | "%direct_int_mul"
  | "%int_div"
  | "%direct_int_div"
  | "%int_lsl" -> true
  | _ -> false

let is_arith_prim name =
  may_overflow_prim name
  ||
  match name with
  | "%int_mod"
  | "%direct_int_mod"
  | "%int_and"
  | "%int_or"
  | "%int_xor"
  | "%int_lsr"
  | "%int_asr" -> true
  | _ -> false

(* The other primitives whose result is an integer within a known range
   (see [extern_range]) *)
let int_result_prim name =
  match name with
  | "caml_string_get"
  | "caml_string_unsafe_get"
  | "caml_bytes_get"
  | "caml_bytes_unsafe_get"
  | "caml_int_compare"
  | "caml_float_compare"
  | "caml_int32_compare"
  | "caml_int64_compare"
  | "caml_nativeint_compare"
  | "caml_equal"
  | "caml_notequal"
  | "caml_lessthan"
  | "caml_lessequal"
  | "caml_greaterthan"
  | "caml_greaterequal"
  | "caml_string_equal"
  | "caml_string_notequal"
  | "caml_ml_string_length"
  | "caml_ml_bytes_length" -> true
  | _ -> false

(* Whether the value of [x] is known to be an integer within the range of
   integers: either its range is known, or it is computed by the generated
   code, which normalizes the result of arithmetic operations. This always
   holds in Wasm. In JavaScript, any other value of type [int] may be any
   number ([st.wild]): an external function can return a length or an
   offset of [2^31] or more. Then, we cannot assume that such a value is
   between [min_int] and [max_int], and the operations which convert their
   operands to 32-bit integers (shifts, bitwise operations, unsigned
   comparisons) do not see its actual value. Comparisons still hold for the
   actual value: a fact gives a bound on its side only. *)
let integer_def st x =
  Var.idx x < Array.length st.defs
  &&
  match st.defs.(Var.idx x) with
  | Expr_def (Constant (Int _), _) -> true
  | Expr_def (Prim (Extern (name, _), _), _) -> is_arith_prim name || int_result_prim name
  | Expr_def (Prim ((Vectlength _ | Not | IsInt _ | Eq _ | Neq _ | Lt | Le | Ult), _), _)
    -> true
  | Param_def _ -> BitSet.mem st.integer_params (Var.idx x)
  | Expr_def _ | Other -> false

let normalized st x =
  (not st.wild)
  ||
  match Var.Tbl.get st.ranges x with
  | Bot | Range _ -> true
  | Top | Tuple _ -> integer_def st x

(* No bound is known on a value which is not normalized *)
let unbounded = Range (Int64.min_int, Int64.max_int)

(* Whether a range can be the range of an integer *)
let in_target st r =
  match r with
  | Range (l, h) -> Int64.(l >= st.min_t && h <= st.max_t)
  | Bot | Top | Tuple _ -> true

let bound_range st b =
  match b with
  | B_const c -> Range (c, c)
  | B_var z -> get st z

let apply_constr st r c =
  match r with
  | Bot -> Bot
  | Tuple _ -> r
  | Top | Range _ -> (
      (* Comparisons are between integers: a bound of unknown range is
         still within the range of integers, so that [x < b] implies
         [x < max_int] *)
      (* A fact only bounds one side of a range. When no range is known
         for [x] ([Top]), it is an integer, see [refine_raw]. *)
      let lo, hi =
        match r with
        | Range _ -> Int64.min_int, Int64.max_int
        | Bot | Top | Tuple _ -> st.min_t, st.max_t
      in
      (* A bound of unknown range is an integer when it is normalized *)
      let integer b =
        match b with
        | B_const _ -> true
        | B_var z -> normalized st z
      in
      let upper b f =
        match bound_range st b with
        | Bot -> Bot
        | Tuple _ -> r
        | Top -> if integer b then meet r (Range (lo, f st.min_t st.max_t)) else r
        | Range (l, h) -> meet r (Range (lo, f l h))
      in
      let lower b f =
        match bound_range st b with
        | Bot -> Bot
        | Tuple _ -> r
        | Top -> if integer b then meet r (Range (f st.min_t st.max_t, hi)) else r
        | Range (l, h) -> meet r (Range (f l h, hi))
      in
      match c with
      | Within (l, h) ->
          (* A bound check converts the index to an unsigned 32-bit
             integer: it tells nothing about a number which may be outside
             the range of integers *)
          if in_target st r then meet r (Range (l, h)) else r
      | In_bounds _ | Min_length _ -> r
      | Lt b -> upper b (fun _ h -> Int64.pred h)
      | Le b -> upper b (fun _ h -> h)
      | Gt b -> lower b (fun l _ -> Int64.succ l)
      | Ge b -> lower b (fun l _ -> l)
      | Eq b -> meet r (bound_range st b)
      | Ne b -> (
          match bound_range st b, r with
          | Bot, _ -> Bot
          | Range (c, c'), Range (l, h) when Int64.(c = c') ->
              if Int64.(l = c && h = c)
              then Bot
              else if Int64.(l = c)
              then Range (Int64.succ l, h)
              else if Int64.(h = c)
              then Range (l, Int64.pred h)
              else r
          | (Top | Range _ | Tuple _), _ -> r)
      | Ult b -> (
          (* [x <u b] implies [0 <= x < b] when [b] is non-negative *)
          match bound_range st b with
          | Bot -> Bot
          | Range (l, h) when Int64.(l >= 0L) && in_target st r ->
              (* The comparison converts its operands to unsigned 32-bit
                 integers *)
              meet r (Range (0L, Int64.pred h))
          | Top | Range _ | Tuple _ -> r))

let constrs env y = Var.Map.find_opt y env.facts |> Option.value ~default:[]

(* The variables with the same value as [z] which have facts in [env]:
   their definition then dominates, so that they are equal to [z] where [z]
   is defined as well. Only the latest ones when there are many (see
   [add_constr]). *)
let same_value st env z =
  let r = rep st z in
  if Var.idx r < Array.length st.reps && BitSet.mem st.shared (Var.idx r)
  then Var.Map.find_opt r env.same |> Option.value ~default:[]
  else if List.is_empty (constrs env r)
  then []
  else [ r ]

(* [x] is computed as [y + k] *)
let offset_def st x =
  match st.defs.(Var.idx x) with
  | Expr_def
      (Prim (Extern ("%int_add", _), ([ Pv y; Pc (Int k) ] | [ Pc (Int k); Pv y ])), _) ->
      Some (y, int_constant k)
  | Expr_def (Prim (Extern ("%int_sub", _), [ Pv y; Pc (Int k) ]), _) ->
      Some (y, Int64.neg (int_constant k))
  | Expr_def _ | Param_def _ | Other -> None

(* The variables [j] computed as [y + k], where [y] has the same value as
   [z], which have facts in [env]: their definition then dominates, so that
   [j] is equal to [z + k] modulo the integer width there. A loop test
   [i + 3 < n] puts its fact on such a variable. Only the latest ones when
   there are many (see [add_constr]). *)
let shifted_facts st env z =
  match Var.Map.find_opt (rep st z) env.offsets with
  | None -> []
  | Some l ->
      List.filter_map
        ~f:(fun (j, k) -> if Var.equal j z then None else Some (j, k, constrs env j))
        l

(* Whether [z + k] does not wrap around when [z] is within range [r] *)
let exact_offset st r k =
  match r with
  | Range (l, h) -> in_target st r && Int64.(add l k >= st.min_t && add h k <= st.max_t)
  | Bot | Top | Tuple _ -> false

(* The range of [y] where the facts [env] hold. We start from the range of
   [y] and apply the facts about [y]. Then, for each variable [j = y + k]
   with facts (see [shifted_facts]), we shift the range [l, h] obtained so
   far to [l + k, h + k], apply the facts about [j], and shift the result
   back by [-k]. This is only valid when [y + k] does not wrap around for
   [y] within [l, h] ([exact_offset]), so that [j] is exactly [y + k]; the
   facts about [y] are applied first since they can narrow its range enough
   for this to hold. The bounds of the facts are taken with their own range
   ([get]), which is not refined. *)
let refine_raw st env y =
  let init =
    match get st y with
    | Top when not (normalized st y) -> unbounded
    | r -> r
  in
  let r = List.fold_left ~f:(apply_constr st) ~init (constrs env y) in
  List.fold_left
    ~f:(fun r (_, k, cs) ->
      match r with
      | Range (l, h) when exact_offset st r k -> (
          match
            List.fold_left
              ~f:(apply_constr st)
              ~init:(Range (Int64.add l k, Int64.add h k))
              cs
          with
          | Range (l', h') -> Range (Int64.sub l' k, Int64.sub h' k)
          | Bot -> Bot
          | Top | Tuple _ -> r)
      | Bot | Range _ | Top | Tuple _ -> r)
    ~init:r
    (shifted_facts st env y)

(* The range of [y] where the facts [env] hold, as an integer: unknown if
   [y] is not normalized and the facts do not bound it on both sides (see
   [refine_raw]). *)
let refine st env y =
  let r = refine_raw st env y in
  if in_target st r then r else Top

let arg_range st env a =
  match a with
  | Pc (Int c) ->
      let c = int_constant c in
      Range (c, c)
  | Pc _ -> Top
  | Pv y -> refine st env y

let pow2_above n =
  (* The smallest power of two strictly larger than [n >= 0] *)
  let rec loop p =
    if Int64.(p > n) || Int64.(p < 0L) then p else loop (Int64.shift_left p 1)
  in
  loop 1L

(* Whether [|x| <= 2^31]. The bounds of a range are computed with [int64]
   arithmetic before [norm] checks them against the integer width: the
   product of two such integers (at most [2^62] in absolute value), or such
   an integer shifted left by less than 31 bits, does not overflow
   [int64]. *)
let small_magnitude x = Int64.(x <= 0x80000000L && x >= -0x80000000L)

let arith_prim st name rs =
  if List.exists ~f:(fun r -> range_equal r Bot) rs
  then Bot
  else
    (* The operands are integers *)
    let rs =
      List.map
        ~f:(fun r ->
          match r with
          | Top | Tuple _ -> Range (st.min_t, st.max_t)
          | Bot | Range _ -> r)
        rs
    in
    let width = Targetint.num_bits () in
    match name, rs with
    | "%int_add", [ Range (a, b); Range (c, d) ] ->
        norm st (Int64.add a c) (Int64.add b d)
    | "%int_sub", [ Range (a, b); Range (c, d) ] ->
        norm st (Int64.sub a d) (Int64.sub b c)
    | "%int_neg", [ Range (a, b) ] -> norm st (Int64.neg b) (Int64.neg a)
    | ("%int_mul" | "%direct_int_mul"), [ Range (a, b); Range (c, d) ]
      when List.for_all ~f:small_magnitude [ a; b; c; d ] ->
        let l = [ Int64.mul a c; Int64.mul a d; Int64.mul b c; Int64.mul b d ] in
        norm
          st
          (List.fold_left ~f:Int64.min ~init:Int64.max_int l)
          (List.fold_left ~f:Int64.max ~init:Int64.min_int l)
    | ("%int_div" | "%direct_int_div"), [ Range (a, b); Range (c, d) ]
      when Int64.(c = d && c > 0L) -> Range (Int64.div a c, Int64.div b c)
    | ("%int_div" | "%direct_int_div"), [ Range (a, b); (Range _ | Top) ] ->
        (* The quotient is not larger than the dividend in absolute
           value, except for [min_int / -1] which overflows *)
        let m = Int64.max (Int64.abs a) (Int64.abs b) in
        norm st (Int64.neg m) m
    | ("%int_mod" | "%direct_int_mod"), [ Range (a, b); d ] ->
        (* The remainder has the sign of the dividend, and is smaller
           than the divisor in absolute value *)
        let m =
          match d with
          | Range (c, d) ->
              Int64.max 0L (Int64.pred (Int64.max (Int64.abs c) (Int64.abs d)))
          | Top | Bot | Tuple _ -> st.max_t
        in
        Range
          ( (if Int64.(a >= 0L) then 0L else Int64.max a (Int64.neg m))
          , if Int64.(b <= 0L) then 0L else Int64.min b m )
    | "%int_and", [ r; r' ] -> (
        let non_negative r =
          match r with
          | Range (l, h) when Int64.(l >= 0L) -> Some h
          | Range _ | Top | Bot | Tuple _ -> None
        in
        match non_negative r, non_negative r' with
        | Some h, Some h' -> Range (0L, Int64.min h h')
        | Some h, None | None, Some h -> Range (0L, h)
        | None, None -> Top)
    | ("%int_or" | "%int_xor"), [ Range (a, b); Range (c, d) ]
      when Int64.(a >= 0L && c >= 0L) ->
        Range (0L, Int64.pred (pow2_above (Int64.max b d)))
    | "%int_lsr", [ r; Range (k, k') ] when Int64.(k >= 0L && k' < of_int width) -> (
        (* Shifting a negative integer by 0 returns it with its sign bit
           cleared, which is not a valid integer: we only return a range
           when this cannot happen *)
        let k = Int64.to_int k in
        let k' = Int64.to_int k' in
        match r with
        | Range (a, b) when Int64.(a >= 0L) ->
            Range (Int64.shift_right_logical a k', Int64.shift_right_logical b k)
        | Range _ | Top | Bot | Tuple _ ->
            if k > 0 then Range (0L, Int64.shift_right st.max_t (k - 1)) else Top)
    | "%int_asr", [ Range (a, b); Range (k, k') ]
      when Int64.(k = k' && k >= 0L && k < of_int width) ->
        let k = Int64.to_int k in
        Range (Int64.shift_right a k, Int64.shift_right b k)
    | "%int_lsl", [ Range (a, b); Range (k, k') ]
      when Int64.(k = k' && k >= 0L && k < 31L) && small_magnitude a && small_magnitude b
      ->
        (* [a] and [b] fit in 32 bits: the shift does not overflow [int64] *)
        let k = Int64.to_int k in
        norm st (Int64.shift_left a k) (Int64.shift_left b k)
    | _ -> Top

let extern_range st name args =
  if is_arith_prim name
  then arith_prim st name args
  else
    match name with
    | "caml_string_get"
    | "caml_string_unsafe_get"
    | "caml_bytes_get"
    | "caml_bytes_unsafe_get" -> (
        match Config.target () with
        | `Wasm -> Range (0L, 255L)
        | `JavaScript ->
            (* A JavaScript string can contain any UTF-16 code unit, for
               instance when converted with [Js.to_bytestring] *)
            Range (0L, 65535L))
    | "caml_int_compare"
    | "caml_float_compare"
    | "caml_int32_compare"
    | "caml_int64_compare"
    | "caml_nativeint_compare" -> Range (-1L, 1L)
    (* Booleans are the integers 0 and 1, and [Bool.to_int] is the identity,
       so these results can be used in arithmetic operations *)
    | "caml_equal"
    | "caml_notequal"
    | "caml_lessthan"
    | "caml_lessequal"
    | "caml_greaterthan"
    | "caml_greaterequal"
    | "caml_string_equal"
    | "caml_string_notequal" -> Range (0L, 1L)
    | "caml_ml_string_length" | "caml_ml_bytes_length" -> Range (0L, max_length st)
    | _ -> Top

let is_mutable_field st z n =
  match st.global_flow with
  | None -> true
  | Some (state, _) -> (
      Var.idx z >= Array.length state.mutable_fields
      || (n = 0 && BitSet.mem st.incremented (Var.idx z))
      ||
      match state.mutable_fields.(Var.idx z) with
      | All_fields -> true
      | Some_fields s -> IntSet.mem n s
      | No_field -> false)

(* Nested blocks are only tracked up to this depth, to ensure termination *)
let depth_threshold = 2

let rec limit depth r =
  match r with
  | Tuple (t, m) ->
      if depth = 0 then Top else Tuple (Array.map ~f:(limit (depth - 1)) t, m)
  | Bot | Range _ | Top -> r

(* The range of a constant, with nested blocks tracked up to depth [depth]
   (see [limit]) *)
let rec constant_range depth c =
  match c with
  | Int c ->
      let c = int_constant c in
      Range (c, c)
  | (Tuple _ | Float_array _) when depth = 0 -> Top
  | Tuple (_, a, _, _) ->
      Tuple (Array.map ~f:(constant_range (depth - 1)) a, Array.length a)
  | Float_array (a, _) -> Tuple (Array.make (Array.length a) Top, Array.length a)
  | _ -> Top

(* The elements of the arrays [y] may be bound to. As in [Typing], we rely
   on the range of [y] rather than on the global flow analysis, which does
   not track constant blocks: an immutable array of constants is compiled to
   a constant. The fields which may be modified have an unknown range. *)
let array_elements st y =
  match get st y with
  | Tuple (t, _) -> Array.fold_left ~f:join ~init:Bot t
  | Bot -> Bot
  | Range _ | Top -> Top

(* The range of the result of a primitive, of the length of an array or of
   the read of a field, given the ranges of its operands *)
let operation_range st e rs =
  match e, rs with
  | Prim (Extern (name, _), _), _ -> extern_range st name rs
  | Prim (Vectlength _, _), _ -> Range (0L, max_array_length st)
  | Field (_, n, _), [ r ] -> (
      match r with
      | Bot -> Bot
      | Tuple (t, _) when n < Array.length t -> t.(n)
      | Tuple _ | Range _ | Top -> Top)
  | _ -> Top

(* As in [Typing], the result of a call is the result of one of the
   functions possibly called, when they are known *)
let call_results st ~call f args =
  match st.global_flow with
  | None -> None
  | Some (state, info) ->
      Global_flow.call_results state info ~call f ~nargs:(List.length args)

let eval_expr st env x e =
  match e with
  | Constant c -> constant_range depth_threshold c
  | Prim ((Array_get _ | Extern ("caml_array_unsafe_get", _)), [ Pv y; _ ]) ->
      array_elements st y
  | Prim
      ( Extern
          (("caml_check_bound" | "caml_check_bound_gen" | "caml_check_bound_float"), _)
      , Pv y :: _ ) ->
      (* The check returns the array *)
      get st y
  | Prim (Extern ("caml_obj_dup", _), [ Pv y ]) -> (
      (* A copy, as of an array literal of constants: it has the same
         length, but its fields may be modified *)
      match get st y with
      | Tuple (t, m) -> Tuple (Array.make (Array.length t) Top, m)
      | (Bot | Range _ | Top) as r -> r)
  | Prim (Extern (("%int_div" | "%direct_int_div"), _), args)
    when List.exists
           ~f:(fun a ->
             match a with
             | Pv y -> (
                 (not (normalized st y))
                 &&
                 match refine st env y with
                 | Top -> true
                 | Bot | Range _ | Tuple _ -> false)
             | Pc _ -> false)
           args ->
      (* The operands are divided as numbers. The other operations either
         convert their operands to 32-bit integers first, or may overflow
         when the range of an operand is unknown. *)
      Top
  | Prim (Extern _, args) -> operation_range st e (List.map ~f:(arg_range st env) args)
  | Prim ((Not | IsInt _ | Eq _ | Neq _ | Lt | Le | Ult), _) ->
      (* Booleans are the integers 0 and 1, and [Bool.to_int] is the identity,
         so these results can be used in arithmetic operations *)
      Range (0L, 1L)
  | Prim (Vectlength _, _) -> operation_range st e []
  | Block (_, lst, _, _, _) ->
      limit
        depth_threshold
        (Tuple
           ( Array.mapi
               ~f:(fun i y -> if is_mutable_field st x i then Top else get st y)
               lst
           , Array.length lst ))
  | Field (y, _, _) -> operation_range st e [ get st y ]
  | Apply { f; args; _ } -> (
      match call_results st ~call:x f args with
      | None -> Top
      | Some l ->
          List.fold_left
            ~f:(fun acc (_, _, returned) ->
              Var.Set.fold (fun y acc -> join acc (get st y)) returned acc)
            ~init:Bot
            l)
  | Prim _ | Closure _ | Special _ -> Top

(* The value of an argument passed on an edge where the facts [env]
   hold *)
let edge_arg_range st env y =
  let r = refine st env y in
  match st.defs.(Var.idx y) with
  | Expr_def ((Prim (Extern (name, _), _) as e), _) when is_arith_prim name ->
      meet r (eval_expr st env y e)
  | Expr_def _ | Param_def _ | Other -> r

(* The candidate bounds of a loop counter [x], from the facts [x <> hi],
   [x < hi], [x <= hi], [x > hi] and [x >= hi], with the kind of fact *)
let guard_bounds env x =
  List.filter_map
    ~f:(fun c ->
      match c with
      | Ne (B_var hi) -> Some (hi, `Ne)
      | Lt (B_var hi) -> Some (hi, `Lt)
      | Le (B_var hi) -> Some (hi, `Le)
      | Gt (B_var hi) -> Some (hi, `Gt)
      | Ge (B_var hi) -> Some (hi, `Ge)
      | Ne (B_const _)
      | Lt (B_const _)
      | Le (B_const _)
      | Gt (B_const _)
      | Ge (B_const _)
      | Eq _ | Ult _ | Within _ | In_bounds _ | Min_length _ -> None)
    (constrs env x)

(* The step of the argument [y] of a loop counter [x], if [y] is [x + 1] or
   [x - 1] *)
let counter_step st x y =
  match offset_def st y with
  | Some (x', 1L) when Var.equal x x' -> Some `Up
  | Some (x', -1L) when Var.equal x x' -> Some `Down
  | Some _ | None -> None

(* Whether field [n] of the blocks [y] may be bound to is never modified:
   all the reads of this field then return the same value *)
let immutable_field st y n =
  Var.idx y < Array.length st.defs
  &&
  match gf_approx st y with
  | Values { known; others = false } when not (Var.Set.is_empty known) ->
      Var.Set.for_all
        (fun z ->
          match gf_def st z with
          | Expr (Block (_, a, _, _, _)) ->
              n < Array.length a && not (is_mutable_field st z n)
          | Expr _ | Phi _ -> false)
        known
  | Values _ | Top -> false

(* An expression whose value only depends on the value of its operands:
   an arithmetic operation, the length of an array or a string, the
   dimension of a bigarray, or the read of a field which is never modified.
   We return a name for the operation and its operands. *)
let pure_expr st e =
  match e with
  | Prim (Extern (name, _), args) when is_arith_prim name -> Some (name, args)
  | Prim (Extern (("caml_ml_string_length" | "caml_ml_bytes_length"), _), args) ->
      Some ("length", args)
  | Prim (Extern ("caml_ba_dim_1", _), args) -> Some ("dim_1", args)
  | Prim (Vectlength kind, args) ->
      Some
        ( (match kind with
          | Generic -> "vectlength"
          | Value -> "vectlength_value"
          | Float -> "vectlength_float")
        , args )
  | Field (y, n, _) when immutable_field st y n ->
      Some ("field" ^ string_of_int n, [ Pv y ])
  | _ -> None

(* Whether [hi] keeps the same value while the parameter [x] is live: [hi]
   is defined in a block which strictly dominates the block of [x], or in an
   enclosing closure ([Dominating]). Then, a path which defines [hi] again
   also goes through an edge entering the block of [x] from outside the loop.
   Otherwise, [hi] has the same value each time it is defined if it is
   computed by a pure expression from operands which keep the same value, as
   when the loop test computes the length of an array again ([Pure r]). But
   [hi] may then not be defined in some iterations, and its range, computed
   with the facts known where it is defined, does not apply to this value:
   [r] is the range of the expression evaluated on the ranges of the
   operands. *)
type invariance =
  | Dominating
  | Pure of range

let dominating st ~param:x hi =
  let pc = st.def_block.(Var.idx x) in
  let pc' = st.def_block.(Var.idx hi) in
  pc' = -1
  || pc <> pc'
     &&
     match
       ( Addr.Hashtbl.find_opt st.dom_intervals pc
       , Addr.Hashtbl.find_opt st.dom_intervals pc' )
     with
     | Some (c, pre, post), Some (c', pre', post') ->
         c <> c' || (pre' <= pre && post <= post')
     | _ -> false

let rec invariance ?(depth = 3) ?(read = get) st ~param:x hi =
  if dominating st ~param:x hi
  then Some Dominating
  else if depth = 0
  then None
  else
    match st.defs.(Var.idx hi) with
    | Expr_def (e, _) -> (
        match pure_expr st e with
        | Some (_, args) ->
            let rs =
              List.map
                ~f:(fun a ->
                  match a with
                  | Pv y -> (
                      match invariance ~depth:(depth - 1) ~read st ~param:x y with
                      | Some Dominating -> Some (read st y)
                      | Some (Pure r) -> Some r
                      | None -> None)
                  | Pc (Int c) ->
                      let c = int_constant c in
                      Some (Range (c, c))
                  | Pc _ -> Some Top)
                args
            in
            if List.exists ~f:Option.is_none rs
            then None
            else Some (Pure (operation_range st e (List.filter_map ~f:Fun.id rs)))
        | None -> None)
    | Param_def _ | Other -> None

let invariant_bound st ~param:x hi = Option.is_some (invariance st ~param:x hi)

(* The variables whose range [invariance st ~param hi] looks at: we run it
   with a function which records the variables read. The ranges do not
   change which variables are read. *)
let invariance_operands st ~param hi acc =
  let acc = ref acc in
  let read _ y =
    acc := y :: !acc;
    Top
  in
  ignore (invariance ~read st ~param hi : invariance option);
  !acc

(* A variable with the same value as [hi] where it is defined (see
   [compute_reps]) *)
let same_rep st hi hi' = Var.equal (rep st hi) (rep st hi')

(* The possible bounds of a loop counter [x] (see [counter_bound]): the
   bounds which are loop invariant and guard all the steps of the counter.
   This does not depend on the ranges, so we only compute it once; whether
   the initial values are on the right side of the bound does. *)
let counter_candidates st x l =
  match Var.Hashtbl.find_opt st.counters x with
  | Some c -> c
  | None ->
      let increments, initial =
        List.partition ~f:(fun (y, _) -> Option.is_some (counter_step st x y)) l
      in
      let c =
        match increments with
        | [] -> None
        | (y, env) :: _ ->
            let dir = Option.get (counter_step st x y) in
            (* The kinds of facts which keep the counter within [hi + c]
               when it is incremented or decremented *)
            let guards c =
              match dir, c with
              | `Up, 0L -> [ `Ne; `Lt ]
              | `Up, _ -> [ `Lt; `Le ]
              | `Down, 0L -> [ `Ne; `Gt ]
              | `Down, _ -> [ `Gt; `Ge ]
            in
            let candidate hi =
              (* Each step [y] of the counter is on an edge where [x] and [hi] are
                 related by a fact of one of the kinds [guards c] (the exit test of the
                 loop), so that [y] remains within [hi + c] when [x] does *)
              let increment_ok c (y, env) =
                Poly.equal (counter_step st x y) (Some dir)
                && List.exists
                     ~f:(fun (hi', g) ->
                       same_rep st hi hi' && List.mem ~eq:Poly.equal g (guards c))
                     (guard_bounds env x)
              in
              if not (invariant_bound st ~param:x hi)
              then None
              else if List.for_all ~f:(increment_ok 0L) increments
              then Some (hi, 0L)
              else
                let c =
                  match dir with
                  | `Up -> 1L
                  | `Down -> -1L
                in
                if List.for_all ~f:(increment_ok c) increments then Some (hi, c) else None
            in
            Some
              { dir
              ; initial
              ; candidates =
                  List.filter_map ~f:candidate (List.map ~f:fst (guard_bounds env x))
              }
      in
      Var.Hashtbl.add st.counters x c;
      c

(* A loop counter [x] which is incremented while [x <> hi] or [x < hi], and
   whose initial values are at most [hi], remains at most [hi] provided that
   [hi] is loop invariant; this is the case of the counter of a [for] loop,
   which the interval domain cannot capture when [hi] is a variable. If it is
   incremented while [x < hi] or [x <= hi], it remains at most [hi + 1]
   (with [x <= hi], [x + 1] may only wrap around to [min_int]). Similarly
   for a counter which is decremented. We return the bound [hi], the
   direction of the loop, the offset [c] such that the counter remains at
   most (or at least) [hi + c], and how [hi] is invariant (see
   [invariance]), if applicable. *)
let counter_bound st x l =
  match counter_candidates st x l with
  | None -> None
  | Some { dir; initial; candidates } ->
      List.find_map
        ~f:(fun (hi, c) ->
          match invariance st ~param:x hi with
          | None -> None
          | Some inv ->
              (* The initial value [y] is on the right side of [hi] *)
              let initial_ok (y, env) =
                List.exists
                  ~f:(fun c ->
                    match dir, c with
                    | `Up, (Le (B_var hi') | Lt (B_var hi'))
                    | `Down, (Ge (B_var hi') | Gt (B_var hi')) -> same_rep st hi hi'
                    | _ -> false)
                  (constrs env y)
                ||
                let hi_range =
                  match inv with
                  | Dominating -> refine st env hi
                  | Pure r -> r
                in
                match dir, refine st env y, hi_range with
                | `Up, Range (_, h), Range (l, _) -> Int64.(h <= l)
                | `Down, Range (l, _), Range (_, h) -> Int64.(l >= h)
                | _ -> false
              in
              if List.for_all ~f:initial_ok initial then Some (hi, dir, c, inv) else None)
        candidates

(* The edges which decrement the counter [x] and its possible bounds (see
   [decreasing_counter_bounds]): the bounds of its other arguments which are
   loop invariant. This does not depend on the ranges, so we only compute it
   once. *)
let decreasing_counter_candidates st x l =
  match Var.Hashtbl.find_opt st.decreasing_counters x with
  | Some c -> c
  | None ->
      let decrements, others =
        List.partition ~f:(fun (y, _) -> Poly.equal (counter_step st x y) (Some `Down)) l
      in
      (* The bounds of an argument [y], including [y] itself *)
      let bounds (y, env) =
        Le (B_var y)
        :: List.filter
             ~f:(fun c ->
               match c with
               | Le (B_var _) | Lt (B_var _) -> true
               | Le (B_const _)
               | Lt (B_const _)
               | Gt _ | Ge _ | Eq _ | Ne _ | Ult _ | Within _ | In_bounds _ | Min_length _
                 -> false)
             (constrs env y)
      in
      (* [c] implies [c'] *)
      let implies c c' =
        match c, c' with
        | (Le (B_var m) | Lt (B_var m)), Le (B_var m') | Lt (B_var m), Lt (B_var m') ->
            Var.equal m m'
        | _ -> false
      in
      let c =
        match decrements, others with
        | [], _ | _, [] -> [], []
        | _, edge :: _ ->
            ( decrements
            , List.filter
                ~f:(fun c ->
                  match c with
                  | Le (B_var m) | Lt (B_var m) ->
                      invariant_bound st ~param:x m
                      && List.for_all
                           ~f:(fun e ->
                             List.exists ~f:(fun c' -> implies c' c) (bounds e))
                           others
                  | _ -> false)
                (bounds edge) )
      in
      Var.Hashtbl.add st.decreasing_counters x c;
      c

(* The bounds [Le (B_var m)] or [Lt (B_var m)] of a counter [x] which is
   decremented: its other arguments are bounded by [m], which is loop
   invariant, and [x] is not [min_int] where it is decremented, so that
   [x - 1] does not wrap around. This is the case of the counter of a [for]
   loop down from [Array.length a - 1], which the interval domain only bounds
   by the range of [Array.length a - 1]. *)
let decreasing_counter_bounds st x l =
  let no_wrap (_, env) =
    match refine st env x with
    | Range (l, _) -> Int64.(l > st.min_t)
    | Bot -> true
    | Top | Tuple _ -> false
  in
  let decrements, candidates = decreasing_counter_candidates st x l in
  if List.for_all ~f:no_wrap decrements then candidates else []

let compute st x =
  match st.defs.(Var.idx x) with
  | Expr_def (e, env) -> eval_expr st env x e
  | Param_def l -> (
      let bound = counter_bound st x l in
      (* Whether all the values of [x] are integers: its arguments are
         normalized, or bounded on both sides *)
      let integer_bound =
        match bound with
        | Some (hi, _, _, _) -> normalized st hi
        | None -> false
      in
      (* The range of an argument. An initial value [y] of a counter going
         up is at most its bound [hi] (see [counter_bound]), which is at
         most [max_int] when it is an integer: [y] is then within the range
         of integers as soon as a fact bounds it from below. Similarly for a
         counter going down. *)
      let arg_range (y, env) =
        match edge_arg_range st env y, bound with
        | Top, Some (_, dir, _, _) when integer_bound && not (normalized st y) -> (
            match dir, refine_raw st env y with
            | `Up, Range (l, _) when Int64.(l >= st.min_t) -> Range (l, st.max_t)
            | `Down, Range (_, h) when Int64.(h <= st.max_t) -> Range (st.min_t, h)
            | _ -> Top)
        | r, _ -> r
      in
      (* Whether all the values of [x] are integers: its arguments are
         normalized, or bounded on both sides *)
      let integer_args =
        (not st.wild)
        || List.for_all
             ~f:(fun ((y, _) as e) ->
               normalized st y
               ||
               match arg_range e with
               | Bot | Range _ -> true
               | Top | Tuple _ -> false)
             l
      in
      (* The steps of the counter only stay clear of [max_int] and
         [min_int] when the counter and its bound are integers *)
      let tame = integer_args && (integer_bound || Option.is_none bound) in
      let arg (y, env) =
        match bound with
        | Some (_, dir, 0L, _)
          when tame && st.fast && Poly.equal (counter_step st x y) (Some dir) ->
            (* Without fixpoint, the range of [x] is not known yet. The
               counter moves from its initial values towards [hi] without
               going past it, so its steps only extend its range up to
               [hi] (see below). *)
            Bot
        | Some (_, dir, 0L, _) when tame && Poly.equal (counter_step st x y) (Some dir)
          -> (
            (* The counter remains at most [hi], and differs from [hi]
               when it is incremented: it is less than [max_int] there,
               so that [x + 1] does not overflow, even when the range of
               [hi] is unknown. Similarly when it is decremented. *)
            let step, r =
              match dir with
              | `Up -> 1L, Range (st.min_t, Int64.pred st.max_t)
              | `Down -> -1L, Range (Int64.succ st.min_t, st.max_t)
            in
            match meet (refine st env x) r with
            | Range (l, h) ->
                meet (refine st env y) (Range (Int64.add l step, Int64.add h step))
            | Bot -> Bot
            | Top | Tuple _ -> edge_arg_range st env y)
        | Some _ | None -> arg_range (y, env)
      in
      let r = List.fold_left ~f:(fun acc e -> join acc (arg e)) ~init:Bot l in
      let r =
        if st.fast && tame
        then
          match bound, r with
          | Some (_, `Up, 0L, _), Range (l, _) -> Range (l, st.max_t)
          | Some (_, `Down, 0L, _), Range (_, h) -> Range (st.min_t, h)
          | _ -> r
        else r
      in
      match bound with
      | None -> r
      | Some _ when not integer_args ->
          (* The counter is at most [hi + c], but it may not be an integer *)
          r
      | Some (hi, dir, c, inv) -> (
          let hi_range =
            match inv with
            | Dominating -> get st hi
            | Pure r -> r
          in
          match dir, hi_range with
          | `Up, Range (_, h) ->
              (* [c >= 0], and [h + c] must not overflow *)
              meet
                r
                (Range
                   ( st.min_t
                   , if Int64.(h > sub st.max_t c) then st.max_t else Int64.add h c ))
          | `Down, Range (l, _) ->
              (* [c <= 0], and [l + c] must not overflow *)
              meet
                r
                (Range
                   ( (if Int64.(l < sub st.min_t c) then st.min_t else Int64.add l c)
                   , st.max_t ))
          | _, Bot -> Bot
          | _, (Top | Tuple _) -> r))
  | Other -> (
      match gf_def st x with
      | Phi { others = true; _ } | Expr _ -> Top
      | Phi { known; others = false; unit } ->
          Var.Set.fold
            (fun y acc -> join acc (get st y))
            known
            (if unit then Range (0L, 0L) else Bot))

type access =
  | Array_access
  | String_access of string
  | Bigarray_access
  | C_bigarray_access of string

(* The primitives which check an index, their first two arguments being
   the accessed object and the index *)
let access name =
  match name with
  | "caml_check_bound" | "caml_check_bound_gen" | "caml_check_bound_float" ->
      Some Array_access
  | "caml_string_get" -> Some (String_access "caml_string_unsafe_get")
  | "caml_bytes_get" -> Some (String_access "caml_bytes_unsafe_get")
  | "caml_string_set" -> Some (String_access "caml_string_unsafe_set")
  | "caml_bytes_set" -> Some (String_access "caml_bytes_unsafe_set")
  | "caml_ba_get_1" | "caml_ba_set_1" -> Some Bigarray_access
  | "caml_ba_c_get_1" -> Some (C_bigarray_access "caml_ba_c_unsafe_get_1")
  | "caml_ba_c_set_1" -> Some (C_bigarray_access "caml_ba_c_unsafe_set_1")
  | _ -> None

let is_access name = Option.is_some (access name)

module Value_key = Hashtbl.Make (struct
  type t = string * [ `Var of int | `Const of int64 ] list

  let equal (name, args) (name', args') =
    String.equal name name'
    && List.equal
         ~eq:(fun a a' ->
           match a, a' with
           | `Var i, `Var i' -> i = i'
           | `Const c, `Const c' -> Int64.equal c c'
           | (`Var _ | `Const _), _ -> false)
         args
         args'

  let hash = Hashtbl.hash
end)

(* Variables with the same value are identified by a representative: a
   checked array access returns the array, and variables computed by the
   same pure expression from operands with the same representatives have
   the same value. Two such variables have the same value where the
   definitions of both dominate. *)
let compute_reps st p =
  let keys = Value_key.create 128 in
  let shape x =
    match st.defs.(Var.idx x) with
    | Expr_def (Prim (Extern (name, _), Pv a :: _), _)
      when match access name with
           | Some Array_access -> true
           | Some (String_access _ | Bigarray_access | C_bigarray_access _) | None ->
               false ->
        (* The check returns the array *)
        `Alias a
    | Expr_def (e, _) -> (
        match pure_expr st e with
        | Some (name, args) -> `Pure (name, args)
        | None -> `Self)
    | Param_def _ | Other -> `Self
  in
  (* The operands whose representative is not known yet *)
  let pending shape =
    let unknown y = st.reps.(Var.idx y) < 0 in
    match shape with
    | `Alias a -> if unknown a then [ a ] else []
    | `Pure (_, args) ->
        List.filter_map
          ~f:(fun a ->
            match a with
            | Pv y when unknown y -> Some y
            | Pv _ | Pc _ -> None)
          args
    | `Self -> []
  in
  (* The representative of [x], once its operands have one *)
  let representative x shape =
    let i = Var.idx x in
    match shape with
    | `Alias a ->
        let r = st.reps.(Var.idx a) in
        BitSet.set st.shared r;
        r
    | `Self -> i
    | `Pure (name, args) -> (
        let args =
          List.map
            ~f:(fun a ->
              match a with
              | Pv y -> Some (`Var st.reps.(Var.idx y))
              | Pc (Int c) -> Some (`Const (int_constant c))
              | Pc _ -> None)
            args
        in
        if List.exists ~f:Option.is_none args
        then i
        else
          let key = name, List.filter_map ~f:Fun.id args in
          match Value_key.find_opt keys key with
          | Some r ->
              BitSet.set st.shared r;
              r
          | None ->
              Value_key.add keys key i;
              (match key with
              | ( ( "length"
                  | "dim_1"
                  | "vectlength"
                  | "vectlength_value"
                  | "vectlength_float" )
                , [ `Var a ] ) ->
                  let a = Var.of_idx a in
                  Var.Hashtbl.replace
                    st.lengths
                    a
                    (x :: (Var.Hashtbl.find_opt st.lengths a |> Option.value ~default:[]))
              | _ -> ());
              i)
  in
  (* The operands of a variable are dealt with first. We use an explicit
     stack, since the blocks are not visited in the order of the
     definitions: a chain of definitions can be long. *)
  let rep x =
    let stack = ref [ x, shape x ] in
    while
      match !stack with
      | [] -> false
      | (y, shape_y) :: rem ->
          (if st.reps.(Var.idx y) >= 0
           then stack := rem
           else
             match pending shape_y with
             | [] ->
                 st.reps.(Var.idx y) <- representative y shape_y;
                 stack := rem
             | l -> stack := List.map ~f:(fun z -> z, shape z) l @ !stack);
          true
    do () done
  in
  Addr.Map.iter
    (fun _ block ->
      List.iter
        ~f:(fun i ->
          match i with
          | Let (x, _) -> if st.reps.(Var.idx x) < 0 then rep x
          | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> ())
        block.body)
    p.blocks

(* The size argument of the primitive which created the array or string
   [a], which is then its length *)
let creation_size st a =
  match st.defs.(Var.idx a) with
  | Expr_def
      ( Prim
          ( Extern
              ( ( "caml_make_vect"
                | "caml_array_make"
                | "caml_uniform_array_make"
                | "caml_floatarray_make"
                | "caml_make_float_vect"
                | "caml_floatarray_create"
                | "caml_array_create_float"
                | "caml_floatarray_create_local"
                | "caml_create_bytes"
                | "caml_create_local_bytes" )
              , _ )
          , size :: _ )
      , _ ) -> Some size
  | Expr_def _ | Param_def _ | Other -> None

(* The variables holding the length of the array, string or bigarray
   [obj], a representative, which have facts in [env]: its array lengths,
   string lengths or dimensions, and the size it was created with. Their
   definition dominates, so that they have the length of [obj] there. *)
let length_vars st env obj =
  List.concat_map
    ~f:(same_value st env)
    ((Var.Hashtbl.find_opt st.lengths obj |> Option.value ~default:[])
    @
    match creation_size st obj with
    | Some (Pv size) -> [ size ]
    | Some (Pc _) | None -> [])

(* Whether [n] is the length of the array, string or bigarray [obj], a
   representative: its array length, string length or dimension, or the size
   it was created with. Whatever the kind of a [Vectlength], it does not
   exceed the length of the array: the float array length is 0 for another
   array, and a [Value] array length only applies to arrays which are not
   float arrays. *)
let is_length st ~obj n =
  (match st.defs.(Var.idx (rep st n)) with
    | Expr_def
        ( Prim
            ( ( Vectlength _
              | Extern
                  (("caml_ml_string_length" | "caml_ml_bytes_length" | "caml_ba_dim_1"), _)
                )
            , [ Pv a ] )
        , _ ) -> Var.equal (rep st a) obj
    | Expr_def _ | Param_def _ | Other -> false)
  ||
  match creation_size st obj with
  | Some (Pv size) -> Var.equal (rep st size) (rep st n)
  | Some (Pc _) | None -> false

(* A lower bound on the length of the array or string [obj], a
   representative of the accessed variable [a]: a string constant, a block
   or a structured constant, or a copy of these, an array or string created
   with a size whose range is known, or the lower bound given by the range
   of [a], which covers all the blocks and constants [a] may be bound to:
   the rows of a literal array of arrays, for instance. We use the range of
   [a] rather than of [obj], which may be refined differently. *)
let rec min_length ?(read = get) st ~accessed:a obj =
  match st.defs.(Var.idx obj) with
  | Expr_def (Prim (Extern ("caml_obj_dup", _), [ Pv y ]), _)
    when Var.idx y < Array.length st.defs ->
      (* A copy, as of an array literal of constants *)
      min_length ~read st ~accessed:y (rep st y)
  | Expr_def (Block (_, l, _, _, _), _) -> Some (Int64.of_int (Array.length l))
  | Expr_def (Constant (Tuple (_, l, _, _)), _) -> Some (Int64.of_int (Array.length l))
  | Expr_def (Constant (Float_array (l, _)), _) -> Some (Int64.of_int (Array.length l))
  | Expr_def (Constant (String s), _) -> Some (Int64.of_int (String.length s))
  | _ -> (
      match creation_size st obj with
      | Some (Pc (Int c)) -> Some (int_constant c)
      | Some (Pv n) -> (
          match read st n with
          | Range (l, _) -> Some l
          | Bot | Top | Tuple _ -> None)
      | Some (Pc _) -> None
      | None -> (
          match read st a with
          | Tuple (_, m) -> Some (Int64.of_int m)
          | Bot | Range _ | Top -> None))

(* The variables whose range [min_length st ~accessed obj] looks at (see
   [invariance_operands]) *)
let min_length_vars st ~accessed obj acc =
  let acc = ref acc in
  let read _ y =
    acc := y :: !acc;
    Top
  in
  ignore (min_length ~read st ~accessed obj : int64 option);
  !acc

(* The terms [(z, k)] such that the index [i] is equal to [z + k] at an
   access where the facts [env] hold: [i] itself, the variables of the same
   value which have facts there (their definition then dominates the
   access), and the same for [y] if [i] is computed as [y + k] *)
let index_terms ?(check = true) st env i =
  let same z =
    z :: List.filter ~f:(fun z' -> not (Var.equal z z')) (same_value st env z)
  in
  let rec terms depth (z, k) acc =
    let acc = List.map ~f:(fun z' -> z', k) (same z) @ acc in
    match offset_def st z with
    | Some (y, k') when depth > 0 && ((not check) || cannot_overflow st z) ->
        terms (depth - 1) (y, Int64.add k k') acc
    | Some _ | None -> acc
  in
  terms 2 (i, 0L) []

(* The upper bounds [(v, c)] of a variable [z] where the facts [env] hold:
   [z <= v + c]. They come from the facts known about [z], from its loop
   counter bounds, and [z <= v] becomes [z <= v - 1] if [z <> v]. Then, [v]
   is replaced by [w] when [v] is computed as [w + k]: [z <= w + k + c]
   holds unless [w + k] is less than [min_int], since a sum which wraps
   around to the negative numbers is less than its exact value. This is the
   case when [k] is nonnegative, or [w] is large enough, in particular when
   it is nonnegative ([nonneg w]). The facts about a variable [j = z + k]
   (see [shifted_facts]) give the bounds [z <= v + c - k], provided that
   [z + k] does not wrap around.

   The bound of a loop counter which is computed again in the loop (see
   [invariance]) may not be defined where the facts hold. The range of such
   a variable, which relies on the facts known where it is defined, does
   not apply to its value there. So, each bound [v] comes with the range of
   its value in this case, to be passed as [range] when looking for the
   upper bounds of [v] in turn. *)
let upper_bounds st ~nonneg ?range env z =
  let cs = constrs env z in
  let direct cs =
    List.filter_map
      ~f:(fun c ->
        match c with
        | Lt (B_var v) -> Some (v, -1L)
        | Le (B_var v) | Eq (B_var v) -> Some (v, 0L)
        | Ult (B_var v) -> (
            (* [z <u v] implies [z < v] when [v] is nonnegative, and [z] is
               an integer: the comparison converts its operands to unsigned
               32-bit integers *)
            match refine st env v with
            | Range (l, _) when Int64.(l >= 0L) && in_target st (refine_raw st env z) ->
                Some (v, -1L)
            | Range _ | Bot | Top | Tuple _ -> None)
        | Lt (B_const _)
        | Le (B_const _)
        | Eq (B_const _)
        | Ult (B_const _)
        | Gt _ | Ge _ | Ne _ | Within _ | In_bounds _ | Min_length _ -> None)
      cs
  in
  let direct cs = List.map ~f:(fun (v, c) -> v, c, None) (direct cs) in
  let shifted =
    let r =
      match range with
      | Some r -> r
      | None -> refine st env z
    in
    List.concat_map
      ~f:(fun (_, k, cs) ->
        if exact_offset st r k
        then List.map ~f:(fun (v, c, range) -> v, Int64.sub c k, range) (direct cs)
        else [])
      (shifted_facts st env z)
  in
  let counter =
    match st.defs.(Var.idx z) with
    | Param_def l ->
        (match counter_bound st z l with
          | Some (hi, `Up, c, Dominating) -> [ hi, c, None ]
          | Some (hi, `Up, c, Pure r) -> [ hi, c, Some r ]
          | Some (_, `Down, _, _) | None -> [])
        @ List.filter_map
            ~f:(fun c ->
              match c with
              | Le (B_var m) | Lt (B_var m) ->
                  let range =
                    match invariance st ~param:z m with
                    | Some (Pure r) -> Some r
                    | Some Dominating | None -> None
                  in
                  Some
                    ( m
                    , (match c with
                      | Le _ -> 0L
                      | _ -> -1L)
                    , range )
              | _ -> None)
            (decreasing_counter_bounds st z l)
    | Expr_def _ | Other -> []
  in
  let not_equal v =
    List.exists
      ~f:(fun c ->
        match c with
        | Ne (B_var v') -> Var.equal (rep st v) (rep st v')
        | _ -> false)
      cs
  in
  let rec normalize depth (v, c, range) acc =
    let acc = (v, c, range) :: acc in
    match offset_def st v with
    | Some (w, k)
      when depth > 0
           && (Int64.(k >= 0L)
              || nonneg w
              || Option.is_none range
                 &&
                 match get st w with
                 | Range (l, _) -> Int64.(add l k >= st.min_t)
                 | Bot | Top | Tuple _ -> false) ->
        (* When [v] may not be defined, neither may [w], and we know
           nothing about the range of its value *)
        normalize (depth - 1) (w, Int64.add c k, Option.map ~f:(fun _ -> Top) range) acc
    | Some _ | None -> acc
  in
  List.fold_left
    ~f:(fun acc (v, c, range) ->
      let c = if Int64.equal c 0L && not_equal v then -1L else c in
      normalize 2 (v, c, range) acc)
    ~init:[]
    (((z, 0L, range) :: direct cs) @ shifted @ counter)

(* The variables [x] depends on *)
let dependencies st x =
  let constr_vars cs acc =
    List.fold_left
      ~f:(fun acc c ->
        match c with
        | Lt (B_var z)
        | Le (B_var z)
        | Gt (B_var z)
        | Ge (B_var z)
        | Eq (B_var z)
        | Ne (B_var z)
        | Ult (B_var z) -> z :: acc
        | Lt (B_const _)
        | Le (B_const _)
        | Gt (B_const _)
        | Ge (B_const _)
        | Eq (B_const _)
        | Ne (B_const _)
        | Ult (B_const _)
        | Within _ | In_bounds _ | Min_length _ -> acc)
      ~init:acc
      cs
  in
  (* The bounds of the facts used by [refine st env y] *)
  let bound_vars env y acc =
    List.fold_left
      ~f:(fun acc (_, _, cs) -> constr_vars cs acc)
      ~init:(constr_vars (constrs env y) acc)
      (shifted_facts st env y)
  in
  let arg_vars env a acc =
    match a with
    | Pc _ -> acc
    | Pv y -> y :: bound_vars env y acc
  in
  let expr_vars env e acc =
    match e with
    | Prim ((Array_get _ | Extern ("caml_array_unsafe_get", _)), [ Pv y; _ ]) -> y :: acc
    | Prim (Extern (name, _), (Pv a :: i :: _ as args)) when is_access name ->
        (* See [valid_index]: the length variables of the object which have
           facts at the access, the size it was created with, and the
           variables the index is computed from *)
        let obj = rep st a in
        let acc =
          List.fold_left
            ~f:(fun acc n -> arg_vars env (Pv n) acc)
            ~init:acc
            (length_vars st env obj)
        in
        let acc = min_length_vars st ~accessed:a obj acc in
        let acc =
          match i with
          | Pv i ->
              List.fold_left
                ~f:(fun acc (z, _) -> arg_vars env (Pv z) acc)
                ~init:acc
                (index_terms ~check:false st env i)
          | Pc _ -> acc
        in
        List.fold_left ~f:(fun acc a -> arg_vars env a acc) ~init:acc args
    | Prim (_, args) -> List.fold_left ~f:(fun acc a -> arg_vars env a acc) ~init:acc args
    | Field (y, _, _) -> y :: acc
    | Block (_, lst, _, _, _) -> Array.to_list lst @ acc
    | Apply { f; args; _ } -> (
        match call_results st ~call:x f args with
        | None -> acc
        | Some l ->
            List.fold_left
              ~f:(fun acc (_, _, returned) ->
                Var.Set.fold (fun y acc -> y :: acc) returned acc)
              ~init:acc
              l)
    | Constant _ | Closure _ | Special _ -> acc
  in
  match st.defs.(Var.idx x) with
  | Expr_def (e, env) -> expr_vars env e []
  | Param_def l ->
      (* The possible bounds of a loop counter, see [counter_bound] *)
      let bounds =
        let _, bounds =
          List.fold_left
            ~f:(fun acc (_, env) ->
              List.fold_left
                ~f:(fun ((seen, bounds) as acc) (hi, _) ->
                  if Var.Set.mem hi seen then acc else Var.Set.add hi seen, hi :: bounds)
                ~init:acc
                (guard_bounds env x))
            ~init:(Var.Set.empty, [])
            l
        in
        List.rev bounds
      in
      List.fold_left
        ~f:(fun acc (y, env) ->
          let acc = arg_vars env (Pv y) acc in
          let acc =
            List.fold_left ~f:(fun acc hi -> hi :: bound_vars env hi acc) ~init:acc bounds
          in
          match st.defs.(Var.idx y) with
          | Expr_def ((Prim (Extern (name, _), _) as e), _) when is_arith_prim name ->
              expr_vars env e acc
          | Expr_def _ | Param_def _ | Other -> acc)
        ~init:
          (List.fold_left
             ~f:(fun acc hi -> invariance_operands st ~param:x hi acc)
             ~init:[]
             bounds)
        l
  | Other -> (
      match gf_def st x with
      | Phi { known; _ } -> Var.Set.elements known
      | Expr _ -> [])

(* We only keep this many facts about a variable, and only record this
   many variables with facts for a given representative, or computed as
   [y + k] for a given [y]; the latest ones, which are the facts of the
   innermost tests. They are all looked at each time the variable is used,
   and the analysis would otherwise take a time quadratic in the number of
   tests of the same variable, or of accesses with the same index. *)
let max_facts = 64

let max_same_value = 16

let max_offsets = 16

let add_latest ~max x l =
  x
  :: (if List.compare_length_with l ~len:max < 0 then l else fst (List.take (max - 1) l))

let add_constr st env y c =
  let cs = constrs env y in
  if List.mem ~eq:Poly.equal c cs
  then env
  else
    let first = List.is_empty cs in
    let same =
      let r = rep st y in
      if first && Var.idx r < Array.length st.reps && BitSet.mem st.shared (Var.idx r)
      then
        let l = Var.Map.find_opt r env.same |> Option.value ~default:[] in
        Var.Map.add r (add_latest ~max:max_same_value y l) env.same
      else env.same
    in
    let offsets =
      match if first then offset_def st y else None with
      | Some (z, k) ->
          let r = rep st z in
          let l = Var.Map.find_opt r env.offsets |> Option.value ~default:[] in
          Var.Map.add r (add_latest ~max:max_offsets (y, k) l) env.offsets
      | None -> env.offsets
    in
    { facts = Var.Map.add y (add_latest ~max:max_facts c cs) env.facts; same; offsets }

let bound_of_arg a =
  match a with
  | Pv z -> Some (B_var z)
  | Pc (Int c) -> Some (B_const (int_constant c))
  | Pc _ -> None

(* The facts known when [v] is true ([pol]) or false *)
let rec add_cond st env v pol =
  match st.defs.(Var.idx v) with
  | Expr_def (Prim (Not, [ Pv w ]), _) -> add_cond st env w (not pol)
  | Expr_def (Prim (((Lt | Le | Eq _ | Neq _ | Ult) as op), [ a; b ]), _) -> (
      match bound_of_arg a, bound_of_arg b with
      | Some ba, Some bb -> (
          let on arg c env =
            match arg with
            | Pv y -> add_constr st env y c
            | Pc _ -> env
          in
          match op, pol with
          | Lt, true -> env |> on a (Lt bb) |> on b (Gt ba)
          | Lt, false -> env |> on a (Ge bb) |> on b (Le ba)
          | Le, true -> env |> on a (Le bb) |> on b (Ge ba)
          | Le, false -> env |> on a (Gt bb) |> on b (Lt ba)
          | Eq _, true | Neq _, false -> env |> on a (Eq bb) |> on b (Eq ba)
          | Eq _, false | Neq _, true -> env |> on a (Ne bb) |> on b (Ne ba)
          | Ult, true -> env |> on a (Ult bb)
          | Ult, false -> env
          | _ -> assert false)
      | _ -> env)
  | Expr_def _ | Param_def _ | Other ->
      add_constr st env v (if pol then Ne (B_const 0L) else Eq (B_const 0L))

(* The widening moves a bound which grows to the closest threshold beyond
   it, or to the bound of target integers *)
let rec widen st th old r =
  match old, r with
  | Range (l, h), Range (l', h') ->
      let above v =
        List.fold_left
          ~f:(fun acc c -> if Int64.(c >= v && c < acc) then c else acc)
          ~init:st.max_t
          th
      in
      let below v =
        List.fold_left
          ~f:(fun acc c -> if Int64.(c <= v && c > acc) then c else acc)
          ~init:st.min_t
          th
      in
      Range
        ( (if Int64.(l' < l) then below l' else l')
        , if Int64.(h' > h) then above h' else h' )
  | Tuple (t, _), Tuple (t', m') -> Tuple (map2_fields (widen st th) t t', m')
  | (Bot | Top | Range _ | Tuple _), _ -> r

let coarse_thresholds st = [ 0L; st.min_t; st.max_t ]

(* The thresholds used to widen the range of a parameter [x]: the bounds of
   the facts known where its arguments are computed or passed, which are the
   likely bounds of a loop counter, and the bounds of integers *)
let thresholds st x =
  let bounds k cs acc =
    List.fold_left
      ~f:(fun acc c ->
        let l =
          match c with
          | Within (l, h) -> [ l; h ]
          | In_bounds _ | Min_length _ -> []
          | Lt b | Le b | Gt b | Ge b | Eq b | Ne b | Ult b -> (
              match bound_range st b with
              | Range (l, h) ->
                  [ Int64.pred l; l; Int64.succ l; Int64.pred h; h; Int64.succ h ]
              | Bot | Top | Tuple _ -> [])
        in
        List.fold_left ~f:(fun acc b -> Int64.sub b k :: acc) ~init:acc l)
      ~init:acc
      cs
  in
  (* The bounds of the facts about [y], and of the facts about the
     variables [j = y + k], both shifted by [-k] and as is: [y] is then
     often incremented by more than [k] *)
  let constr_bounds env y acc =
    List.fold_left
      ~f:(fun acc (_, k, cs) -> bounds k cs (bounds 0L cs acc))
      ~init:(bounds 0L (constrs env y) acc)
      (shifted_facts st env y)
  in
  (* The facts on an argument [y] known in [env], and on the operands of
     its definition *)
  let arg_bounds env y acc =
    let acc = constr_bounds env y acc in
    match st.defs.(Var.idx y) with
    | Expr_def (Prim (Extern (name, _), args), def_env) when is_arith_prim name ->
        List.fold_left
          ~f:(fun acc a ->
            match a with
            | Pv z -> constr_bounds def_env z (constr_bounds env z acc)
            | Pc _ -> acc)
          ~init:acc
          args
    | Expr_def _ | Param_def _ | Other -> acc
  in
  let coarse = coarse_thresholds st in
  match st.defs.(Var.idx x) with
  | Param_def l ->
      List.fold_left ~f:(fun acc (y, env) -> arg_bounds env y acc) ~init:coarse l
  | Other -> (
      match gf_def st x with
      | Phi { known; others = false; _ } ->
          Var.Set.fold (fun y acc -> arg_bounds empty_env y acc) known coarse
      | Phi { others = true; _ } | Expr _ -> coarse)
  | Expr_def _ -> coarse

(* A set of integers below a given bound, from which the smallest element
   can be taken: a binary heap, with a bit set to add each element only
   once *)
module Int_heap : sig
  type t

  val create_full : int -> t
  (** All the integers below the bound *)

  val is_empty : t -> bool

  val add : t -> int -> unit

  val pop_min : t -> int
end = struct
  type t =
    { heap : int array
    ; mutable size : int
    ; mem : BitSet.t
    }

  let create_full n =
    let mem = BitSet.create' n in
    for i = 0 to n - 1 do
      BitSet.set mem i
    done;
    (* A sorted array is a heap *)
    { heap = Array.init n ~f:(fun i -> i); size = n; mem }

  let is_empty h = h.size = 0

  let add h x =
    if not (BitSet.mem h.mem x)
    then (
      BitSet.set h.mem x;
      let i = ref h.size in
      h.size <- h.size + 1;
      while !i > 0 && h.heap.((!i - 1) / 2) > x do
        h.heap.(!i) <- h.heap.((!i - 1) / 2);
        i := (!i - 1) / 2
      done;
      h.heap.(!i) <- x)

  let pop_min h =
    let res = h.heap.(0) in
    BitSet.unset h.mem res;
    h.size <- h.size - 1;
    let x = h.heap.(h.size) in
    let i = ref 0 in
    let continue = ref true in
    while !continue do
      let l = (2 * !i) + 1 in
      if l >= h.size
      then continue := false
      else
        let c = if l + 1 < h.size && h.heap.(l + 1) < h.heap.(l) then l + 1 else l in
        if h.heap.(c) < x
        then (
          h.heap.(!i) <- h.heap.(c);
          i := c)
        else continue := false
    done;
    if h.size > 0 then h.heap.(!i) <- x;
    res
end

(* Whether [i] is a valid index of [obj] where [x] is defined. A variable
   index is equal to [z + k] for each of its terms (see [index_terms]). It
   is valid if it has already been checked against [obj], or if it is
   nonnegative and either less than a lower bound of the length of [obj] (see
   [min_length]; the facts known about the variables holding this length
   tell more), or at most [n - 1] for a length [n] of [obj] (see
   [upper_bounds]). *)
let valid_constant_index st ~at:x ~length i =
  Var.idx x < Array.length st.defs
  && (match i with
    | Pv i -> Var.idx i < Var.Tbl.length st.ranges
    | Pc (Int _) -> true
    | Pc _ -> false)
  &&
  match st.defs.(Var.idx x) with
  | Expr_def (_, env) -> (
      match arg_range st env i with
      | Range (l, h) -> Int64.(l >= 0L && h < of_int length)
      | Bot | Top | Tuple _ -> false)
  | Param_def _ | Other -> false

let valid_index st ~at:x ~obj i =
  let analysed z = Var.idx z < Array.length st.defs in
  Var.idx x < Array.length st.defs
  && (match i with
    | Pv i -> analysed i
    | Pc (Int _) -> true
    | Pc _ -> false)
  && analysed obj
  &&
  match st.defs.(Var.idx x) with
  | Expr_def (_, env) when analysed (rep st obj) ->
      let accessed = obj in
      let obj = rep st obj in
      let terms =
        match i with
        | Pv i -> List.filter ~f:(fun (z, _) -> analysed z) (index_terms st env i)
        | Pc _ -> []
      in
      List.exists
        ~f:(fun (z, k) ->
          Int64.equal k 0L
          && List.exists
               ~f:(fun c ->
                 match c with
                 | In_bounds a -> Var.equal a obj
                 | _ -> false)
               (constrs env z))
        terms
      ||
      let lower, upper =
        match i with
        | Pc (Int c) -> int_constant c, int_constant c
        | Pv _ | Pc _ ->
            List.fold_left
              ~f:(fun (l, h) (z, k) ->
                (* A fact may bound a single side of an index which is not
                   normalized *)
                match refine_raw st env z with
                | Range (l', h') ->
                    ( (if Int64.(l' < st.min_t) then l else Int64.max l (Int64.add l' k))
                    , if Int64.(h' > st.max_t) then h else Int64.min h (Int64.add h' k) )
                | Bot | Top | Tuple _ -> l, h)
              ~init:(Int64.min_int, Int64.max_int)
              terms
      in
      let min_length =
        List.fold_left
          ~f:(fun m n ->
            if analysed n
            then
              match refine st env n with
              | Range (l, _) -> Int64.max m l
              | Bot | Top | Tuple _ -> m
            else m)
          ~init:(min_length st ~accessed obj |> Option.value ~default:0L)
          (length_vars st env obj)
      in
      let min_length =
        List.fold_left
          ~f:(fun m c ->
            match c with
            | Min_length n -> Int64.max m n
            | _ -> m)
          ~init:min_length
          (constrs env obj)
      in
      let upper_bounds ?range z =
        upper_bounds st ~nonneg:(fun w -> is_length st ~obj w) ?range env z
      in
      let below_length (v, c) = Int64.(c <= -1L) && analysed v && is_length st ~obj v in
      Int64.(lower >= 0L)
      && (Int64.(upper < min_length)
         || List.exists
              ~f:(fun (z, k) ->
                List.exists
                  ~f:(fun (v, c, range) ->
                    let c = Int64.add c k in
                    below_length (v, c)
                    ||
                    (* [z + k <= v + c] and [v <= w + c'] *)
                    (not (Var.equal v z))
                    && analysed v
                    && List.exists
                         ~f:(fun (w, c', _) -> below_length (w, Int64.add c c'))
                         (upper_bounds ?range v))
                  (upper_bounds z))
              terms)
  | Expr_def _ | Param_def _ | Other -> false

(* The variables whose range is looked at: the results of arithmetic
   operations (see [cannot_overflow]) and the accesses whose index may be
   valid (see [valid_index]) *)
let is_root st x =
  match st.defs.(Var.idx x) with
  | Expr_def (Prim (Extern (name, _), _), _) -> is_arith_prim name || is_access name
  | Expr_def _ | Param_def _ | Other -> false

let analyse ~fast ~global_flow p =
  let t = Timer.make () in
  let max_t = Targetint.to_int64 (Targetint.max_int ()) in
  let min_t = Targetint.to_int64 (Targetint.min_int ()) in
  let n = Var.count () in
  let st =
    { min_t
    ; max_t
    ; ranges = Var.Tbl.make () Top
    ; defs = Array.make n Other
    ; def_block = Array.make n (-2)
    ; dom_intervals = Addr.Hashtbl.create 128
    ; global_flow
    ; fast
    ; wild =
        (match Config.target () with
        | `JavaScript -> true
        | `Wasm -> false)
    ; integer_params = BitSet.create' n
    ; incremented = BitSet.create' n
    ; reps = Array.make n (-1)
    ; lengths = Var.Hashtbl.create 128
    ; shared = BitSet.create' n
    ; counters = Var.Hashtbl.create 128
    ; decreasing_counters = Var.Hashtbl.create 128
    }
  in
  let set_def_block x pc = st.def_block.(Var.idx x) <- pc in
  (* The definitions are recorded beforehand, since [add_cond] looks up the
     definition of a condition, which may be bound in an enclosing closure
     not processed yet. The facts known where they are evaluated are filled
     in below. *)
  (* In JavaScript, the ranges are only used to remove bound checks: we
     only record the facts known in the closures which contain an access.
     Wasm also needs to know which arithmetic operations may overflow. *)
  let accesses_only = fast || st.wild in
  (* The blocks which contain an access *)
  let access_blocks = ref Addr.Set.empty in
  Addr.Map.iter
    (fun pc block ->
      List.iter
        ~f:(fun i ->
          match i with
          | Let (x, e) -> (
              st.defs.(Var.idx x) <- Expr_def (e, empty_env);
              match e with
              | Prim (Extern (name, _), _) when accesses_only && is_access name ->
                  access_blocks := Addr.Set.add pc !access_blocks
              | _ -> ())
          | Offset_ref (x, _) -> (
              (* A block not known to the global flow analysis has escaped:
                 all its fields are then considered as mutable *)
              match gf_approx st x with
              | Values { known; _ } ->
                  Var.Set.iter (fun z -> BitSet.set st.incremented (Var.idx z)) known
              | Top -> ())
          | Assign _ | Set_field _ | Array_set _ | Event _ -> ())
        block.body)
    p.blocks;
  compute_reps st p;
  let loop_params = BitSet.create' n in
  let order = ref [] in
  let param_defs = Array.make n [] in
  let edge env (pc, args) =
    let block = Addr.Map.find pc p.blocks in
    List.iter2
      ~f:(fun x y -> param_defs.(Var.idx x) <- (y, env) :: param_defs.(Var.idx x))
      block.params
      args
  in
  Code.fold_closures
    p
    (fun _ params ((pc, _) as cont) _ () ->
      let closure = pc in
      List.iter ~f:(fun x -> set_def_block x (-1)) params;
      (* We may only look at the closures which contain an access
         ([accesses_only]). We still record where the variables of the
         other closures are defined, see [dominating]. *)
      let relevant =
        (not accesses_only)
        || Code.traverse
             { fold = Code.fold_children }
             (fun pc' relevant ->
               let block = Addr.Map.find pc' p.blocks in
               Addr.Hashtbl.replace st.dom_intervals pc' (closure, 0, 0);
               List.iter ~f:(fun x -> set_def_block x pc') block.params;
               List.iter
                 ~f:(fun i ->
                   match i with
                   | Let (x, _) -> set_def_block x pc'
                   | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> ())
                 block.body;
               relevant || Addr.Set.mem pc' !access_blocks)
             pc
             p.blocks
             false
      in
      if relevant
      then (
        List.iter ~f:(fun x -> order := x :: !order) params;
        (* The arguments passed to the first block of the closure *)
        edge empty_env cont;
        (* Record the definitions of a block, and the arguments passed by its
         branch, with the facts [env] known at its entry. Returns the facts
         known at its exit. *)
        let process_block pc env =
          let block = Addr.Map.find pc p.blocks in
          List.iter
            ~f:(fun x ->
              set_def_block x pc;
              order := x :: !order)
            block.params;
          let env =
            List.fold_left
              ~f:(fun env i ->
                match i with
                | Let (x, e) -> (
                    st.defs.(Var.idx x) <- Expr_def (e, env);
                    set_def_block x pc;
                    order := x :: !order;
                    (* The index is checked against the length of the array or
                     string. The check of a bigarray access depends on its
                     layout. *)
                    let checked max a i =
                      add_constr
                        st
                        (add_constr st env i (Within (0L, Int64.pred max)))
                        i
                        (In_bounds (rep st a))
                    in
                    (* A checked access with the constant index [c]: the
                     length is at least [c + 1] *)
                    let longer a c env =
                      let c = int_constant c in
                      if Int64.(c >= 0L)
                      then add_constr st env (rep st a) (Min_length (Int64.succ c))
                      else env
                    in
                    let constant_index a i env =
                      match i with
                      | Pc (Int c) -> longer a c env
                      | Pv i -> (
                          match st.defs.(Var.idx i) with
                          | Expr_def (Constant (Int c), _) -> longer a c env
                          | Expr_def _ | Param_def _ | Other -> env)
                      | Pc _ -> env
                    in
                    match e with
                    | Prim (Extern (name, _), Pv a :: i :: _) -> (
                        let checked max =
                          constant_index
                            a
                            i
                            (match i with
                            | Pv i -> checked max a i
                            | Pc _ -> env)
                        in
                        match access name with
                        | Some Array_access -> checked (max_array_length st)
                        | Some (String_access _) -> checked (max_length st)
                        | Some (C_bigarray_access _) ->
                            (* The dimension of a bigarray is not bounded *)
                            checked (Int64.succ st.max_t)
                        | Some Bigarray_access | None -> env)
                    | _ -> env)
                | Assign (x, y) ->
                    (* [y] is a possible value of the parameter [x], as if
                     passed by a branch: [x] is only read once the
                     exception handler is entered, and it is not assigned
                     anymore then (see [Code.invariant]) *)
                    param_defs.(Var.idx x) <- (y, env) :: param_defs.(Var.idx x);
                    env
                | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> env)
              ~init:env
              block.body
          in
          (match block.branch with
          | Branch cont | Poptrap cont -> edge env cont
          | Cond (v, cont1, cont2) ->
              edge (add_cond st env v true) cont1;
              edge (add_cond st env v false) cont2
          | Switch (_, a) -> Array.iter ~f:(fun cont -> edge env cont) a
          | Pushtrap (cont1, x, ((pc2, _) as cont2)) ->
              set_def_block x pc2;
              order := x :: !order;
              edge env cont1;
              edge env cont2
          | Return _ | Raise _ | Stop -> ());
          block, env
        in
        let g = Structure.control_flow_graph p.blocks pc in
        let dom = Structure.dominator_tree g in
        Addr.Set.iter
          (fun pc ->
            if Structure.is_loop_header g pc
            then
              List.iter
                ~f:(fun x -> BitSet.set loop_params (Var.idx x))
                (Addr.Map.find pc p.blocks).params)
          (Structure.get_nodes g);
        let preds = Addr.Hashtbl.create 16 in
        Addr.Set.iter
          (fun pc' ->
            Code.fold_children
              p.blocks
              pc'
              (fun pc'' () ->
                Addr.Hashtbl.replace
                  preds
                  pc''
                  (1 + (Addr.Hashtbl.find_opt preds pc'' |> Option.value ~default:0)))
              ())
          (Structure.get_nodes g);
        (* A preorder traversal of the dominator tree, with an explicit stack
         since the tree can be deep *)
        let counter = ref 0 in
        let stack = Stack.create () in
        Stack.push (`Enter (pc, empty_env)) stack;
        while not (Stack.is_empty stack) do
          match Stack.pop stack with
          | `Exit (pc, pre) ->
              Addr.Hashtbl.replace st.dom_intervals pc (closure, pre, !counter)
          | `Enter (pc, env) ->
              let pre = !counter in
              incr counter;
              let block, env = process_block pc env in
              Stack.push (`Exit (pc, pre)) stack;
              (* The children are pushed in decreasing order, so as to be
               visited in increasing order *)
              List.iter
                ~f:(fun pc' ->
                  let env =
                    match block.branch with
                    | Cond (v, (pc1, _), (pc2, _))
                      when pc1 <> pc2 && Addr.Hashtbl.find preds pc' = 1 ->
                        if pc' = pc1
                        then add_cond st env v true
                        else if pc' = pc2
                        then add_cond st env v false
                        else env
                    | _ -> env
                  in
                  Stack.push (`Enter (pc', env)) stack)
                (List.rev (Addr.Set.elements (Structure.get_edges dom pc)))
        done))
    ();
  Array.iteri
    ~f:(fun i l -> if not (List.is_empty l) then st.defs.(i) <- Param_def l)
    param_defs;
  if st.wild
  then (
    (* A block parameter is an integer when all its arguments are: we start
       from all the parameters, and remove the ones with an argument which
       is not an integer, until no more is found *)
    let users = Array.make n [] in
    let stack = ref [] in
    let remove i =
      if BitSet.mem st.integer_params i
      then (
        BitSet.unset st.integer_params i;
        stack := i :: !stack)
    in
    Array.iteri
      ~f:(fun i l -> if not (List.is_empty l) then BitSet.set st.integer_params i)
      param_defs;
    Array.iteri
      ~f:(fun i l ->
        List.iter
          ~f:(fun (y, _) ->
            match st.defs.(Var.idx y) with
            | Param_def _ -> users.(Var.idx y) <- i :: users.(Var.idx y)
            | Expr_def _ | Other -> if not (integer_def st y) then remove i)
          l)
      param_defs;
    while
      match !stack with
      | [] -> false
      | i :: rem ->
          stack := rem;
          List.iter ~f:remove users.(i);
          true
    do () done);
  let order = List.rev !order in
  if fast
  then (
    (* The variables are processed once, in the order of their definitions.
       The range of a variable not computed yet is unknown, which is sound:
       a loop counter is bounded by [counter_bound], and the range of the
       other block parameters with an argument defined later is unknown. *)
    List.iter ~f:(fun x -> Var.Tbl.set st.ranges x (compute st x)) order;
    if times () then Format.eprintf "  integer range analysis (fast): %a@." Timer.print t;
    st)
  else
    (* We only compute the ranges of the roots and of the variables they
     depend on. [deps] records the reverse dependencies between these
     variables. *)
    let needed = BitSet.create' n in
    let stack = ref [] in
    (* The variables of the closures we looked at. In the other closures,
       we still compute the range of the variables defined by an expression,
       with no fact known where they are defined: the initial value of the
       index of a recursive function is often passed by such a closure. The
       range of their block parameters remains unknown. *)
    let listed = BitSet.create' n in
    List.iter ~f:(fun x -> BitSet.set listed (Var.idx x)) order;
    let others = ref [] in
    let push x =
      if not (BitSet.mem needed (Var.idx x))
      then
        if BitSet.mem listed (Var.idx x)
        then (
          BitSet.set needed (Var.idx x);
          stack := x :: !stack)
        else
          match st.defs.(Var.idx x) with
          | Expr_def _ ->
              BitSet.set needed (Var.idx x);
              others := x :: !others;
              stack := x :: !stack
          | Param_def _ | Other -> ()
    in
    List.iter ~f:(fun x -> if is_root st x then push x) order;
    let deps = Array.make n [] in
    (* The dependencies of the current variable already recorded *)
    let seen = BitSet.create' n in
    let rec visit () =
      match !stack with
      | [] -> ()
      | x :: rem ->
          stack := rem;
          let l = dependencies st x in
          List.iter
            ~f:(fun y ->
              if not (BitSet.mem seen (Var.idx y))
              then (
                BitSet.set seen (Var.idx y);
                deps.(Var.idx y) <- x :: deps.(Var.idx y);
                push y))
            l;
          List.iter ~f:(fun y -> BitSet.unset seen (Var.idx y)) l;
          visit ()
    in
    visit ();
    let order =
      List.rev_append
        !others
        (List.filter ~f:(fun x -> BitSet.mem needed (Var.idx x)) order)
    in
    (* The range of the other variables remains unknown: should the range of
     one of them be read although [dependencies] does not list it, this is
     sound *)
    List.iter ~f:(fun x -> Var.Tbl.set st.ranges x Bot) order;
    (* Every cycle of dependencies goes through a loop header, a function
     parameter, or a value read from the heap or returned by a function *)
    let widened x =
      match st.defs.(Var.idx x) with
      | Expr_def
          ( ( Field _ | Apply _
            | Prim ((Array_get _ | Extern ("caml_array_unsafe_get", _)), _) )
          , _ ) -> true
      | Expr_def _ -> false
      | Param_def _ -> BitSet.mem loop_params (Var.idx x)
      | Other -> true
    in
    (* We only widen after a range has grown twice, which is enough for
     short loops. After many steps, we only use coarse thresholds, to
     ensure termination: the bounds of the facts may grow as well. *)
    let updates = Array.make n 0 in
    (* The variables whose range was widened beyond the join of its values *)
    let widened_vars = BitSet.create' n in
    (* The variables are processed in the order of their definitions, each
     time taking the first one whose range has to be computed again: a
     variable is then usually processed after the variables it depends on.
     With a queue, a change would reach a variable once for each length of
     a path leading to it, which takes a quadratic time for a long sequence
     of conditional updates of a counter. *)
    let vars = Array.of_list order in
    let position = Array.make n (-1) in
    Array.iteri ~f:(fun k x -> position.(Var.idx x) <- k) vars;
    let worklist = Int_heap.create_full (Array.length vars) in
    while not (Int_heap.is_empty worklist) do
      let x = vars.(Int_heap.pop_min worklist) in
      let old = get st x in
      let r = join old (compute st x) in
      let i = Var.idx x in
      let r =
        if widened x && updates.(i) >= 2
        then (
          let r' =
            widen
              st
              (if updates.(i) < 20 then thresholds st x else coarse_thresholds st)
              old
              r
          in
          if not (range_equal r r') then BitSet.set widened_vars i;
          r')
        else r
      in
      if not (range_equal old r)
      then (
        updates.(i) <- updates.(i) + 1;
        Var.Tbl.set st.ranges x r;
        List.iter
          ~f:(fun y ->
            let k = position.(Var.idx y) in
            if k >= 0 then Int_heap.add worklist k)
          deps.(i))
    done;
    (* Narrowing, starting from the variables whose range was widened, and
     propagating the changes. From a post-fixpoint, refining the range of a
     variable with the value it is computed from preserves the soundness of
     the result, whatever the order. Each variable is visited at most twice,
     which ensures termination. *)
    let visits = Array.make n 0 in
    let queue = Queue.create () in
    let queued = BitSet.create' n in
    let push x =
      let i = Var.idx x in
      if visits.(i) < 2 && not (BitSet.mem queued i)
      then (
        BitSet.set queued i;
        Queue.push x queue)
    in
    List.iter ~f:(fun x -> if BitSet.mem widened_vars (Var.idx x) then push x) order;
    while not (Queue.is_empty queue) do
      let x = Queue.pop queue in
      let i = Var.idx x in
      BitSet.unset queued i;
      visits.(i) <- visits.(i) + 1;
      let old = get st x in
      let r = meet old (compute st x) in
      if not (range_equal old r)
      then (
        Var.Tbl.set st.ranges x r;
        List.iter ~f:push deps.(i))
    done;
    if times () then Format.eprintf "  integer range analysis: %a@." Timer.print t;
    if debug ()
    then
      List.iter
        ~f:(fun x ->
          match get st x with
          | (Range _ | Tuple _) as r ->
              Format.eprintf "%a: %a@." Var.print x print_range r
          | Bot | Top -> ())
        order;
    st

let f ~global_flow_state ~global_flow_info p =
  analyse ~fast:false ~global_flow:(Some (global_flow_state, global_flow_info)) p

let fast p = analyse ~fast:true ~global_flow:None p
