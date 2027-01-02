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
module W = Wasm_ast
open Code_generation

let times = Debug.find "times"

let count_conversions = Debug.find ~even_if_quiet:true "count-conversions"

let count_conversion_sites = Debug.find ~even_if_quiet:true "count-conversion-sites"

(* With [--debug count-conversion-sites], the function being translated
   (with its compilation unit) and the number of conversion sites so far, to
   name the counter of each site *)
let current_function = ref ""

let conversion_sites = ref 0

(* Whether all functions use the CPS calling convention. With double
   translation, functions are direct-style, and some of them additionally have
   a CPS version (see [Gc_target.double_translation]). *)
let effects_cps () =
  match Config.effects () with
  | `Cps -> true
  | `Disabled | `Jspi | `Double_translation | `Native -> false

(* Find the conversions [x = caml_js_from_float(y)] such that all uses of [x]
   are arguments of JavaScript calls in the same function: [y] can then be
   passed directly to these calls as a [f64].

   Also find the conversions [z = caml_js_to_float(r)] and
   [z = caml_js_to_bool(r)] where [r] is only used there and is the result
   of a JavaScript call immediately preceding the conversion: this call can
   then directly return a [f64] or an [i32], stored in [z]. The conversion
   may raise an exception or call a [valueOf] method, so it must be
   performed exactly when it was in the original program.

   A variable used in another function than the one defining it is a free
   variable of a closure. *)
let js_conversions p closures =
  let is_js_call name =
    match name with
    | "%caml_js_opt_call"
    | "%caml_js_opt_fun_call"
    | "%caml_js_opt_meth_call"
    | "%caml_js_opt_new"
    | "%caml_js_opt_object"
    | "caml_js_set" -> true
    | _ -> false
  in
  let returns_js_value name =
    match name with
    | "%caml_js_opt_call"
    | "%caml_js_opt_fun_call"
    | "%caml_js_opt_meth_call"
    | "caml_js_get" -> true
    | _ -> false
  in
  let float_defs = Var.Hashtbl.create 16 in
  let conversion_defs = Var.Hashtbl.create 16 in
  Addr.Map.iter
    (fun _ block ->
      ignore
        (List.fold_left
           ~f:(fun prev i ->
             match i with
             | Event _ -> prev
             | _ -> (
                 let is_prev r =
                   match prev with
                   | Some r' -> Var.equal r r'
                   | None -> false
                 in
                 (match i with
                 | Let (x, Prim (Extern ("caml_js_from_float", _), [ Pv y ])) ->
                     Var.Hashtbl.replace float_defs x y
                 | Let (z, Prim (Extern ("caml_js_to_float", _), [ Pv r ])) when is_prev r
                   -> Var.Hashtbl.replace conversion_defs z (r, `F64)
                 | Let (z, Prim (Extern ("caml_js_to_bool", _), [ Pv r ])) when is_prev r
                   -> Var.Hashtbl.replace conversion_defs z (r, `I32)
                 | _ -> ());
                 match i with
                 | Let (r, Prim (Extern (name, _), _)) when returns_js_value name ->
                     Some r
                 | _ -> None))
           ~init:None
           block.body))
    p.blocks;
  let folded = Var.Hashtbl.create 16 in
  let results = Var.Hashtbl.create 16 in
  let result_targets = Var.Hashtbl.create 16 in
  if Var.Hashtbl.length float_defs > 0 || Var.Hashtbl.length conversion_defs > 0
  then (
    (* We only count the uses of the candidate variables *)
    let candidate = Var.Tbl.make () false in
    Var.Hashtbl.iter (fun x _ -> Var.Tbl.set candidate x true) float_defs;
    Var.Hashtbl.iter (fun _ (r, _) -> Var.Tbl.set candidate r true) conversion_defs;
    Var.Map.iter
      (fun _ { Closure_conversion.free_variables; _ } ->
        List.iter ~f:(fun x -> Var.Tbl.set candidate x false) free_variables)
      closures;
    let uses = Var.Tbl.make () 0 in
    let js_uses = Var.Tbl.make () 0 in
    let incr tbl x = Var.Tbl.set tbl x (Var.Tbl.get tbl x + 1) in
    Addr.Map.iter
      (fun _ block ->
        Freevars.iter_block_free_vars
          (fun x -> if Var.Tbl.get candidate x then incr uses x)
          block;
        List.iter
          ~f:(fun i ->
            match i with
            | Let (_, Prim (Extern (name, _), args)) when is_js_call name ->
                List.iter
                  ~f:(fun a ->
                    match a with
                    | Pv x when Var.Tbl.get candidate x -> incr js_uses x
                    | Pv _ | Pc _ -> ())
                  args
            | _ -> ())
          block.body)
      p.blocks;
    Var.Hashtbl.iter
      (fun x y ->
        if Var.Tbl.get candidate x && Var.Tbl.get uses x = Var.Tbl.get js_uses x
        then Var.Hashtbl.add folded x y)
      float_defs;
    Var.Hashtbl.iter
      (fun z (r, kind) ->
        if Var.Tbl.get candidate r && Var.Tbl.get uses r = 1
        then (
          Var.Hashtbl.add results r (z, kind);
          Var.Hashtbl.add result_targets z ()))
      conversion_defs);
  folded, results, result_targets

(* A function called through closures with a calling convention
   different from the generic one: its code [body] is called by a
   wrapper with the generic calling convention *)
type wrapped_function =
  { body : Var.t
  ; boxed_params : bool  (** Whether the parameters are all boxed *)
  }

module Generate (Target : Target_sig.S) = struct
  open Target

  type ctx =
    { live : int array
    ; in_cps : Effects.in_cps
    ; global_flow_info : Global_flow.info
    ; fun_info : Call_graph_analysis.t
    ; types : Typing.t
    ; js_float_args : Var.t Var.Hashtbl.t
          (* [x] is bound to [y] when the conversion [x = caml_js_from_float(y)] is
             folded into the JavaScript calls using [x] *)
    ; js_results : (Var.t * [ `F64 | `I32 ]) Var.Hashtbl.t
          (* [r] is bound to [z] when the conversion [z = caml_js_to_float(r)]
             ([`F64]) or [z = caml_js_to_bool(r)] ([`I32]) is folded into the
             JavaScript call defining [r] *)
    ; js_result_targets : unit Var.Hashtbl.t
    ; raising_funcs : unit Var.Hashtbl.t
    ; wrapped_funcs : wrapped_function Var.Hashtbl.t
          (* Functions which can also be called through a closure,
             with a calling convention different from the generic one
             (raising functions, unboxed parameters or return value);
             the original name is used for the wrapper *)
    ; blocks : block Addr.Map.t
    ; closures : Closure_conversion.closure Var.Map.t
    ; global_context : Code_generation.context
    ; cps_pairs : Var.t Var.Map.t
          (** Double translation: maps the direct-style version of a
              function to its CPS version. Both versions share a closure,
              which holds their code pointers (see [Gc_target.double_translation]). *)
    ; cps_sides : Var.Set.t  (** Double translation: the CPS versions *)
    ; pair_of : (Var.t * Var.t) Var.Map.t
          (** Double translation: maps the variable bound to a closure with
              two versions (by [caml_cps_closure]) to these versions *)
    ; public_name : Var.t Var.Map.t
          (** Double translation: maps each version of a function to the
              variable bound to their shared closure (see [pair_of]) *)
    ; implicit_conversions : bool
          (* Whether the arguments of the primitive being translated may be
             converted implicitly (see [convert]) *)
    }

  let label_index_opt context pc =
    let rec index_rec context pc i =
      match context with
      | `Block pc' :: _ when pc = pc' -> Some i
      | (`Block _ | `Skip | `Catch) :: rem -> index_rec rem pc (i + 1)
      | [] -> None
    in
    index_rec context pc 0

  let label_index context pc =
    match label_index_opt context pc with
    | Some i -> i
    | None -> assert false

  let catch_index context =
    let rec index_rec context i =
      match context with
      | `Catch :: _ -> Some i
      | (`Block _ | `Skip | `Return) :: rem -> index_rec rem (i + 1)
      | [] -> None
    in
    index_rec context 0

  let bound_error_pc = -1

  let zero_divide_pc = -2

  type normalized =
    | Normalized
    | Unnormalized

  type repr =
    | Value
    | Float
    | Float32
    | Int of normalized
    | Int32
    | Nativeint
    | Int64

  let repr_type r : Typing.typ option =
    match r with
    | Value -> None
    | Float -> Some (Number (Float, Unboxed))
    | Float32 -> Some (Number (Float32, Unboxed))
    | Int Normalized -> Some (Int Normalized)
    | Int Unnormalized -> Some (Int Unnormalized)
    | Int32 -> Some (Number (Int32, Unboxed))
    | Nativeint -> Some (Number (Nativeint, Unboxed))
    | Int64 -> Some (Number (Int64, Unboxed))

  let repr_wasm_type r =
    match r with
    | Value -> Type.value
    | Float -> F64
    | Float32 -> F32
    | Int _ | Int32 | Nativeint -> I32
    | Int64 -> I64

  let specialized_primitive_type (_, params, result) =
    { W.params = List.map ~f:repr_wasm_type params; result = [ repr_wasm_type result ] }

  let specialized_primitives =
    let h = String.Hashtbl.create 18 in
    List.iter
      ~f:(fun (nm, typ) -> String.Hashtbl.add h nm typ)
      [ "caml_int32_bswap", (`Pure, [ Int32 ], Int32)
      ; "caml_nativeint_bswap", (`Pure, [ Nativeint ], Nativeint)
      ; "caml_int64_bswap", (`Pure, [ Int64 ], Int64)
      ; "caml_int32_compare", (`Pure, [ Int32; Int32 ], Int Normalized)
      ; "caml_nativeint_compare", (`Pure, [ Nativeint; Nativeint ], Int Normalized)
      ; "caml_int64_compare", (`Pure, [ Int64; Int64 ], Int Normalized)
      ; "caml_string_geti8", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_string_geti16", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_string_get16", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_string_get16u", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_string_get32", (`Mutator, [ Value; Int Normalized ], Int32)
      ; "caml_string_get32u", (`Mutator, [ Value; Int Normalized ], Int32)
      ; "caml_string_get64", (`Mutator, [ Value; Int Normalized ], Int64)
      ; "caml_string_get64u", (`Mutator, [ Value; Int Normalized ], Int64)
      ; "caml_string_getf32", (`Mutator, [ Value; Int Normalized ], Float32)
      ; "caml_string_getf32u", (`Mutator, [ Value; Int Normalized ], Float32)
      ; "caml_bytes_geti8", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_bytes_geti16", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_bytes_get16", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_bytes_get16u", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_bytes_get32", (`Mutator, [ Value; Int Normalized ], Int32)
      ; "caml_bytes_get32u", (`Mutator, [ Value; Int Normalized ], Int32)
      ; "caml_bytes_get64", (`Mutator, [ Value; Int Normalized ], Int64)
      ; "caml_bytes_get64u", (`Mutator, [ Value; Int Normalized ], Int64)
      ; "caml_bytes_getf32", (`Mutator, [ Value; Int Normalized ], Float32)
      ; "caml_bytes_getf32u", (`Mutator, [ Value; Int Normalized ], Float32)
      ; "caml_bytes_set8", (`Mutator, [ Value; Int Normalized; Int Unnormalized ], Value)
      ; "caml_bytes_set16", (`Mutator, [ Value; Int Normalized; Int Unnormalized ], Value)
      ; "caml_bytes_set16u", (`Mutator, [ Value; Int Normalized; Int Unnormalized ], Value)
      ; "caml_bytes_set32", (`Mutator, [ Value; Int Normalized; Int32 ], Value)
      ; "caml_bytes_set32u", (`Mutator, [ Value; Int Normalized; Int32 ], Value)
      ; "caml_bytes_set64", (`Mutator, [ Value; Int Normalized; Int64 ], Value)
      ; "caml_bytes_set64u", (`Mutator, [ Value; Int Normalized; Int64 ], Value)
      ; "caml_bytes_setf32", (`Mutator, [ Value; Int Normalized; Float32 ], Value)
      ; "caml_bytes_setf32u", (`Mutator, [ Value; Int Normalized; Float32 ], Value)
      ; "caml_lxm_next", (`Mutable, [ Value ], Int64)
      ; "caml_ba_uint8_geti8", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_ba_uint8_geti16", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_ba_uint8_get16", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_ba_uint8_get16u", (`Mutator, [ Value; Int Normalized ], Int Normalized)
      ; "caml_ba_uint8_get32", (`Mutator, [ Value; Int Normalized ], Int32)
      ; "caml_ba_uint8_get32u", (`Mutator, [ Value; Int Normalized ], Int32)
      ; "caml_ba_uint8_get64", (`Mutator, [ Value; Int Normalized ], Int64)
      ; "caml_ba_uint8_get64u", (`Mutator, [ Value; Int Normalized ], Int64)
      ; "caml_ba_uint8_getf32", (`Mutator, [ Value; Int Normalized ], Float32)
      ; "caml_ba_uint8_getf32u", (`Mutator, [ Value; Int Normalized ], Float32)
      ; ( "caml_ba_uint8_set8"
        , (`Mutator, [ Value; Int Normalized; Int Unnormalized ], Value) )
      ; ( "caml_ba_uint8_set16"
        , (`Mutator, [ Value; Int Normalized; Int Unnormalized ], Value) )
      ; ( "caml_ba_uint8_set16u"
        , (`Mutator, [ Value; Int Normalized; Int Unnormalized ], Value) )
      ; "caml_ba_uint8_set32", (`Mutator, [ Value; Int Normalized; Int32 ], Value)
      ; "caml_ba_uint8_set32u", (`Mutator, [ Value; Int Normalized; Int32 ], Value)
      ; "caml_ba_uint8_set64", (`Mutator, [ Value; Int Normalized; Int64 ], Value)
      ; "caml_ba_uint8_set64u", (`Mutator, [ Value; Int Normalized; Int64 ], Value)
      ; "caml_ba_uint8_setf32", (`Mutator, [ Value; Int Normalized; Float32 ], Value)
      ; "caml_ba_uint8_setf32u", (`Mutator, [ Value; Int Normalized; Float32 ], Value)
      ; "caml_round_float", (`Pure, [ Float ], Float)
      ; "caml_nextafter_float", (`Pure, [ Float; Float ], Float)
      ; "caml_classify_float", (`Pure, [ Float ], Int Normalized)
      ; "caml_ldexp_float", (`Pure, [ Float; Int Normalized ], Float)
      ; "caml_erf_float", (`Pure, [ Float ], Float)
      ; "caml_erfc_float", (`Pure, [ Float ], Float)
      ; "caml_fma_float", (`Pure, [ Float; Float; Float ], Float)
      ; "caml_float_compare", (`Pure, [ Float; Float ], Int Normalized)
      ; "caml_round_float32_bytecode", (`Pure, [ Float32 ], Float32)
      ; "caml_nextafter_float32_bytecode", (`Pure, [ Float32; Float32 ], Float32)
      ; "caml_classify_float32_bytecode", (`Pure, [ Float32 ], Int Normalized)
      ; "caml_ldexp_float32_bytecode", (`Pure, [ Float32; Int Normalized ], Float32)
      ; "caml_erf_float32_bytecode", (`Pure, [ Float32 ], Float32)
      ; "caml_erfc_float32_bytecode", (`Pure, [ Float32 ], Float32)
      ; "caml_fma_float32_bytecode", (`Pure, [ Float32; Float32; Float32 ], Float32)
      ; "caml_simd_float32_min_bytecode", (`Pure, [ Float32; Float32 ], Float32)
      ; "caml_simd_float32_max_bytecode", (`Pure, [ Float32; Float32 ], Float32)
      ; "caml_float32_compare", (`Pure, [ Float32; Float32 ], Int Normalized)
      ; "caml_float16_of_double", (`Pure, [ Float ], Int32)
      ; "caml_double_of_float16", (`Pure, [ Int32 ], Float)
      ];
    h

  let float_bin_op op f g =
    let* f = f in
    let* g = g in
    return (W.BinOp (F64 op, f, g))

  let float_un_op op f =
    let* f = f in
    return (W.UnOp (F64 op, f))

  let float32_bin_op op f g =
    let* f = f in
    let* g = g in
    return (W.BinOp (F32 op, f, g))

  let float32_un_op op f =
    let* f = f in
    return (W.UnOp (F32 op, f))

  let int32_bin_op op f g =
    let* f = f in
    let* g = g in
    return (W.BinOp (I32 op, f, g))

  let int64_bin_op op f g =
    let* f = f in
    let* g = g in
    return (W.BinOp (I64 op, f, g))

  let int64_shift_op op f g =
    let* f = f in
    let* g = g in
    return (W.BinOp (I64 op, f, I64ExtendI32 (S, g)))

  let nativeint_bin_op op f g =
    let* f = f in
    let* g = g in
    return (W.BinOp (I32 op, f, g))

  let get_type ctx p =
    match p with
    | Pv x -> Typing.var_type ctx.types x
    | Pc c -> Typing.constant_type c

  (* With [--debug count-conversions], count the representation conversions
     executed at run time, per kind. With [--debug count-conversion-sites],
     also count them per site. The counters are mutable globals imported
     from modules "conversions" and "conversion-sites", which the JavaScript
     runtime creates on demand and prints on exit. *)
  let counted kind e =
    let count ~import_module name e =
      let* e = e in
      match e with
      | W.Const _
      | W.RefI31 (Const _)
      | W.BinOp (_, Const _, Const _)
      | W.LocalGet _ | W.GlobalGet _ ->
          (* The conversion of a constant, or a tagging cancelling an
             untagging: this costs nothing *)
          return e
      | _ ->
          let* g =
            register_import ~import_module ~name (Global { mut = true; typ = I64 })
          in
          seq
            (instr (W.GlobalSet (g, W.BinOp (I64 Add, W.GlobalGet g, W.Const (I64 1L)))))
            (return e)
    in
    let e =
      if count_conversions () || count_conversion_sites ()
      then count ~import_module:"conversions" kind e
      else e
    in
    if count_conversion_sites ()
    then (
      incr conversion_sites;
      count
        ~import_module:"conversion-sites"
        (Printf.sprintf "%s %s #%d" kind !current_function !conversion_sites)
        e)
    else e

  module Conv = struct
    let box_float e = counted "box_f64" (Memory.box_float e)

    let unbox_float e = counted "unbox_f64" (Memory.unbox_float e)

    let box_float32 e = counted "box_f32" (Memory.box_float32 e)

    let unbox_float32 e = counted "unbox_f32" (Memory.unbox_float32 e)

    let box_int32 e = counted "box_i32" (Memory.box_int32 e)

    let unbox_int32 e = counted "unbox_i32" (Memory.unbox_int32 e)

    let box_int64 e = counted "box_i64" (Memory.box_int64 e)

    let unbox_int64 e = counted "unbox_i64" (Memory.unbox_int64 e)

    let box_nativeint e = counted "box_nativeint" (Memory.box_nativeint e)

    let unbox_nativeint e = counted "unbox_nativeint" (Memory.unbox_nativeint e)

    let tag e = counted "tag" (Value.val_int e)

    let untag e = counted "untag" (Value.int_val e)

    let normalize e = counted "normalize" Arith.((e lsl const 1l) asr const 1l)

    (* Shifting an unnormalized integer to compare it *)
    let shift e = counted "shift" Arith.(e lsl const 1l)
  end

  let dummy_number (n : Typing.boxed_number) =
    return
      (match n with
      | Int32 | Nativeint -> W.Const (I32 0l)
      | Int64 -> Const (I64 0L)
      | Float -> Const (F64 0.)
      | Float32 -> Const (F32 0.))

  let conversion c e =
    match c with
    | Unbox_i32 -> Conv.unbox_int32 e
    | Unbox_i64 -> Conv.unbox_int64 e
    | Unbox_nativeint -> Conv.unbox_nativeint e
    | Unbox_f64 -> Conv.unbox_float e
    | Unbox_f32 -> Conv.unbox_float32 e
    | Box_i32 -> Conv.box_int32 e
    | Box_i64 -> Conv.box_int64 e
    | Box_nativeint -> Conv.box_nativeint e
    | Box_f64 -> Conv.box_float e
    | Box_f32 -> Conv.box_float32 e
    | Untag_int -> Conv.untag e
    | Normalize_int -> Conv.normalize e
    | Tag_int -> Conv.tag e

  let check_conversions = Debug.find "invariant"

  (* The conversions are explicit in the IR, placed by [Lcm]. Those left
     implicit ([implicit]) are the conversions of constants, performed at
     compile time; those of the arguments of a JavaScript primitive which
     examines their types itself ([Any_representation]), but for boxings;
     the untagging of the first operand of [%int_lsr]; the conversions in
     wrappers and when continuing after a direct call; and the dummy
     values used on dead paths. With [--debug invariant], any other
     conversion is an error. *)
  let convert ?(implicit = false) ~(from : Typing.typ) ~(into : Typing.typ) e =
    match Typing.conversion ~from ~into with
    | Some c ->
        if (not implicit) && Config.Flag.lcm () && check_conversions ()
        then
          failwith
            (Printf.sprintf
               "Generate.convert: conversion %s not made explicit"
               (Code.Print.wasm_conversion_name c));
        conversion c e
    | None -> (
        if not (Typing.kind_mismatch ~from ~into)
        then e
        else
          (* A number of another kind is expected, on a dead path: use a
             dummy value *)
          match into with
          | Number (n, _) -> dummy_number n
          | _ -> return (W.Const (I32 0l)))

  let load_and_box ctx x = convert ~from:(Typing.var_type ctx.types x) ~into:Top (load x)

  let rec transl_prim_arg ctx ?(typ = Typing.Top) x =
    match folded_js_float ctx x with
    | Some y ->
        (* The definition of [x] was not generated *)
        convert ~from:Top ~into:typ (JavaScript.from_float y)
    | None ->
        convert
          ~implicit:
            (ctx.implicit_conversions
            ||
            (* The conversion of a constant is performed at compile time *)
            match x with
            | Pc _ -> true
            | Pv _ -> false)
          ~from:(get_type ctx x)
          ~into:typ
          (match x with
          | Pv x -> load x
          | Pc c -> Constant.translate ~unboxed:false c)

  (* The unboxed float [y] when the conversion [x = caml_js_from_float(y)] is
     folded into the JavaScript calls using [x] *)
  and folded_js_float ctx x =
    match x with
    | Pv x -> (
        match folded_js_float_var ctx x with
        | Some y -> Some (transl_prim_arg ctx ~typ:(Number (Float, Unboxed)) (Pv y))
        | None -> None)
    | Pc _ -> None

  (* A toplevel variable [x] used far from its definition is stored in a
     global (see [Globalize]). The conversion is then not folded: this would
     keep [y] alive in a local until the last use of [x]. *)
  and folded_js_float_var ctx x =
    if Var.Set.mem x ctx.global_context.globalized_variables
    then None
    else Var.Hashtbl.find_opt ctx.js_float_args x

  let transl_js_arg ctx x : js_arg =
    match folded_js_float ctx x with
    | Some y -> `F64 y
    | None -> (
        match get_type ctx x with
        | Int _ -> `I32 (transl_prim_arg ctx ~typ:(Int Normalized) x)
        | _ -> `Value (transl_prim_arg ctx x))

  (* The representations in which integers of types [tx] and [ty] are
     compared: unnormalized integers are shifted, which is cheaper than
     normalizing them *)
  let int_comparison_types (tx : Typing.typ) (ty : Typing.typ) : Typing.typ * Typing.typ =
    match tx, ty with
    | Int Unnormalized, Int Unnormalized
    | Int Normalized, Int Unnormalized
    | Int Unnormalized, Int Normalized -> Int Unnormalized, Int Unnormalized
    | _ -> Int Normalized, Int Normalized

  let translate_int_comparison ctx op x y =
    let tx, ty = int_comparison_types (get_type ctx x) (get_type ctx y) in
    let x = transl_prim_arg ctx ~typ:tx x in
    let y = transl_prim_arg ctx ~typ:ty y in
    match tx with
    | Int Unnormalized -> op (Conv.shift x) (Conv.shift y)
    | _ -> op x y

  (* The representations in which values of types [tx] and [ty] are tested
     for equality by [translate_int_equality] *)
  let int_equality_types (tx : Typing.typ) (ty : Typing.typ) : Typing.typ * Typing.typ =
    match tx, ty with
    | Int Normalized, Int Normalized -> tx, ty
    | Int (Normalized | Unnormalized), Int (Normalized | Unnormalized) ->
        Int Unnormalized, Int Unnormalized
    | _ -> Top, Top

  let translate_int_equality ctx ~int_only ~negate x y =
    match get_type ctx x, get_type ctx y with
    | (Int Normalized as typ), Int Normalized ->
        (if negate then Arith.( <> ) else Arith.( = ))
          (transl_prim_arg ctx ~typ x)
          (transl_prim_arg ctx ~typ y)
    | Int (Normalized | Unnormalized), Int (Normalized | Unnormalized) ->
        (if negate then Arith.( <> ) else Arith.( = ))
          (Conv.shift (transl_prim_arg ctx ~typ:(Int Unnormalized) x))
          (Conv.shift (transl_prim_arg ctx ~typ:(Int Unnormalized) y))
    | Top, Top when not (int_only || Config.Flag.wasi ()) ->
        Value.js_eqeqeq
          ~negate
          (transl_prim_arg ctx ~typ:Top x)
          (transl_prim_arg ctx ~typ:Top y)
    | Bot, _ | _, Bot ->
        (* this is deadcode *)
        (if negate then Value.phys_neq else Value.phys_eq)
          (transl_prim_arg ctx ~typ:Top x)
          (transl_prim_arg ctx ~typ:Top y)
    | (Int _ | Number _ | Tuple _ | Bigarray _ | Null), _
    | _, (Int _ | Number _ | Tuple _ | Bigarray _ | Null)
    | Top, Top (* when [int_only] or wasi is enabled *) ->
        (* Only Top may contain JavaScript values, and the arguments of an
           integer equality test are never JavaScript values *)
        (if negate then Value.phys_neq else Value.phys_eq)
          (transl_prim_arg ctx ~typ:Top x)
          (transl_prim_arg ctx ~typ:Top y)

  let js_primitives =
    let h = String.Hashtbl.create 16 in
    List.iter
      ~f:(fun (nm, _, f) ->
        String.Hashtbl.add h nm (fun ctx result l ->
            f (fun x -> transl_prim_arg ctx x) (fun x -> transl_js_arg ctx x) result l))
      Target.js_primitives;
    h

  let internal_primitives =
    let h = String.Hashtbl.create 128 in
    List.iter
      ~f:(fun (nm, k, f) ->
        String.Hashtbl.add
          h
          nm
          ( k
          , Typing.Values
          , false
          , Typing.Top
          , fun ctx _ _ l -> f (fun x -> transl_prim_arg ctx x) l ))
      internal_primitives;
    List.iter
      ~f:(fun (nm, k, _) ->
        let f = String.Hashtbl.find js_primitives nm in
        (* The arguments are translated according to their types (see
           [transl_js_arg]) *)
        String.Hashtbl.add
          h
          nm
          ( k
          , Typing.Any_representation
          , false
          , Typing.Top
          , fun ctx _ _ l -> f ctx `Value l ))
      Target.js_primitives;
    h

  (* The argument types [args] tell [Lcm] which conversions to make
     explicit *)
  let register_prim
      name
      ~(args : Typing.prim_args)
      ?(unbox = false)
      ?(ret_typ = Typing.Top)
      kind
      f =
    String.Hashtbl.add internal_primitives name (kind, args, unbox, ret_typ, f)

  let invalid_arity name l ~expected =
    failwith
      (Printf.sprintf
         "Invalid arity for primitive %s. Expecting %d but used with %d."
         name
         expected
         (List.length l))

  let is_unboxed typ =
    match typ with
    | Some (Typing.Number (_, Unboxed)) -> true
    | _ -> false

  let int_n = Typing.Int Normalized

  let int_u = Typing.Int Unnormalized

  let float_u = Typing.Number (Float, Unboxed)

  let float32_u = Typing.Number (Float32, Unboxed)

  let int32_u = Typing.Number (Int32, Unboxed)

  let int64_u = Typing.Number (Int64, Unboxed)

  let nativeint_u = Typing.Number (Nativeint, Unboxed)

  let register_un_prim name k ?typ ?ret_typ f =
    let arg1 = Option.value ~default:Typing.Top typ in
    register_prim
      name
      k
      ~args:(Typed [ arg1 ])
      ~unbox:(is_unboxed typ)
      ?ret_typ
      (fun ctx _ _ l ->
        match l with
        | [ x ] -> f (transl_prim_arg ctx ?typ x)
        | l -> invalid_arity name l ~expected:1)

  let register_un_prim_ctx name ?typ ?ret_typ f =
    let arg1 = Option.value ~default:Typing.Top typ in
    register_prim
      name
      `Mutator
      ~args:(Typed [ arg1 ])
      ~unbox:(is_unboxed typ)
      ?ret_typ
      (fun ctx context _ l ->
        match l with
        | [ x ] -> f context (transl_prim_arg ctx ?typ x)
        | l -> invalid_arity name l ~expected:1)

  let register_bin_prim name k ?tx ?ty ?ret_typ f =
    let unbox = is_unboxed tx || is_unboxed ty in
    let arg1 = Option.value ~default:Typing.Top tx in
    let arg2 = Option.value ~default:Typing.Top ty in
    register_prim
      name
      k
      ~args:(Typed [ arg1; arg2 ])
      ~unbox
      ?ret_typ
      (fun ctx _ _ l ->
        match l with
        | [ x; y ] -> f (transl_prim_arg ctx ?typ:tx x) (transl_prim_arg ctx ?typ:ty y)
        | _ -> invalid_arity name l ~expected:2)

  let register_arith_bin_prim name k ~typ f =
    register_bin_prim name k ~tx:typ ~ty:typ ~ret_typ:typ f

  let register_bin_prim_ctx name ?tx ?ty ?ret_typ f =
    let unbox = is_unboxed tx || is_unboxed ty in
    let arg1 = Option.value ~default:Typing.Top tx in
    let arg2 = Option.value ~default:Typing.Top ty in
    register_prim
      name
      `Mutator
      ~args:(Typed [ arg1; arg2 ])
      ~unbox
      ?ret_typ
      (fun ctx context _ l ->
        match l with
        | [ x; y ] ->
            f context (transl_prim_arg ctx ?typ:tx x) (transl_prim_arg ctx ?typ:ty y)
        | _ -> invalid_arity name l ~expected:2)

  let register_tern_prim name ?ty ?tz ?ret_typ f =
    let unbox = is_unboxed ty || is_unboxed tz in
    let arg2 = Option.value ~default:Typing.Top ty in
    let arg3 = Option.value ~default:Typing.Top tz in
    register_prim
      name
      `Mutator
      ~args:(Typed [ Typing.Top; arg2; arg3 ])
      ~unbox
      ?ret_typ
      (fun ctx _ _ l ->
        match l with
        | [ x; y; z ] ->
            f
              (transl_prim_arg ctx x)
              (transl_prim_arg ctx ?typ:ty y)
              (transl_prim_arg ctx ?typ:tz z)
        | _ -> invalid_arity name l ~expected:3)

  let register_tern_prim_ctx name ?ty ?tz ?ret_typ f =
    let unbox = is_unboxed ty || is_unboxed tz in
    let arg2 = Option.value ~default:Typing.Top ty in
    let arg3 = Option.value ~default:Typing.Top tz in
    register_prim
      name
      `Mutator
      ~args:(Typed [ Typing.Top; arg2; arg3 ])
      ~unbox
      ?ret_typ
      (fun ctx context _ l ->
        match l with
        | [ x; y; z ] ->
            f
              context
              (transl_prim_arg ctx x)
              (transl_prim_arg ctx ?typ:ty y)
              (transl_prim_arg ctx ?typ:tz z)
        | _ -> invalid_arity name l ~expected:3)

  (* The argument types of a binary primitive, computed from its hint and
     from the types of its arguments by [f] *)
  let binary_args f =
    Typing.Computed
      (fun ~hint ~info:_ args ->
        match args with
        | [ (_, tx); (_, ty) ] ->
            let tx, ty = f hint tx ty in
            [ tx; ty ]
        | _ -> List.map ~f:(fun _ -> Typing.Top) args)

  (* The representations in which the arguments of a polymorphic comparison
     are compared: integers as given by [int_types], numbers of a same kind
     unboxed, and other values by the runtime function *)
  let comparison_types ~int_types (hint : Optimization_hint.ccall option) tx ty =
    match hint, tx, ty with
    | _, Typing.Int _, Typing.Int _ -> int_types tx ty
    | Some (Hint_int Int32), _, _ | _, Number (Int32, _), Number (Int32, _) ->
        int32_u, int32_u
    | Some (Hint_int Nativeint), _, _ | _, Number (Nativeint, _), Number (Nativeint, _) ->
        nativeint_u, nativeint_u
    | Some (Hint_int Int64), _, _ | _, Number (Int64, _), Number (Int64, _) ->
        int64_u, int64_u
    | _, Number (Float, _), Number (Float, _) -> float_u, float_u
    | _, Number (Float32, _), Number (Float32, _) -> float32_u, float32_u
    | _ -> Top, Top

  let register_comparison name ~int_types cmp_boxed_int cmp_float cmp_int =
    register_prim
      name
      `Mutator
      ~args:(binary_args (comparison_types ~int_types))
      ~ret_typ:int_n
      (fun ctx _ hint l ->
        match l with
        | [ x; y ] -> (
            match get_type ctx x, get_type ctx y with
            | Int _, Int _ -> cmp_int ctx x y
            | tx, ty -> (
                let tx, ty = comparison_types ~int_types hint tx ty in
                let x = transl_prim_arg ctx ~typ:tx x in
                let y = transl_prim_arg ctx ~typ:ty y in
                match tx with
                | Number (Int32, _) -> int32_bin_op cmp_boxed_int x y
                | Number (Nativeint, _) -> nativeint_bin_op cmp_boxed_int x y
                | Number (Int64, _) -> int64_bin_op cmp_boxed_int x y
                | Number (Float, _) -> float_bin_op cmp_float x y
                | Number (Float32, _) -> float32_bin_op cmp_float x y
                | _ ->
                    let* f =
                      register_import
                        ~name
                        (Fun { W.params = [ Type.value; Type.value ]; result = [ I32 ] })
                    in
                    let* x = x in
                    let* y = y in
                    return (W.Call (f, [ x; y ]))))
        | _ -> invalid_arity name l ~expected:2)

  let float_of_float32 f =
    let* f = f in
    return (W.F64PromoteF32 f)

  let float32_of_float f =
    let* f = f in
    return (W.F32DemoteF64 f)

  let lift_float_un_op op f = float32_of_float (op (float_of_float32 f))

  let lift_float_bin_op op f g =
    float32_of_float (op (float_of_float32 f) (float_of_float32 g))

  let () =
    register_bin_prim
      "caml_floatarray_unsafe_get"
      `Mutable
      ~ty:int_n
      ~ret_typ:float_u
      Memory.float_array_get;
    register_bin_prim
      "caml_array_unsafe_get_indexed_by_int32"
      `Mutable
      ~ty:int32_u
      (fun x y -> Memory.gen_array_get x y);
    register_bin_prim
      "caml_array_unsafe_get_indexed_by_int64"
      `Mutable
      ~ty:int64_u
      (fun x y ->
        let y =
          let* y = y in
          return (W.I32WrapI64 y)
        in
        Memory.gen_array_get x y);
    register_bin_prim
      "caml_array_unsafe_get_indexed_by_nativeint"
      `Mutable
      ~ty:nativeint_u
      (fun x y -> Memory.gen_array_get x y);
    register_tern_prim "caml_array_unsafe_set" ~ty:int_n (fun x y z ->
        seq (Memory.gen_array_set x y z) Value.unit);
    register_tern_prim "caml_array_unsafe_set_addr" ~ty:int_n (fun x y z ->
        seq (Memory.array_set x y z) Value.unit);
    register_tern_prim "caml_floatarray_unsafe_set" ~ty:int_n ~tz:float_u (fun x y z ->
        seq (Memory.float_array_set x y z) Value.unit);
    register_tern_prim "caml_array_unsafe_set_indexed_by_int32" ~ty:int32_u (fun x y z ->
        seq (Memory.gen_array_set x y z) Value.unit);
    register_tern_prim "caml_array_unsafe_set_indexed_by_int64" ~ty:int64_u (fun x y z ->
        let y =
          let* y = y in
          return (W.I32WrapI64 y)
        in
        seq (Memory.gen_array_set x y z) Value.unit);
    register_tern_prim
      "caml_array_unsafe_set_indexed_by_nativeint"
      ~ty:nativeint_u
      (fun x y z -> seq (Memory.gen_array_set x y z) Value.unit);
    register_bin_prim
      "caml_string_unsafe_get"
      `Pure
      ~ty:int_n
      ~ret_typ:int_n
      Memory.bytes_get;
    register_bin_prim
      "caml_bytes_unsafe_get"
      `Mutable
      ~ty:int_n
      ~ret_typ:int_n
      Memory.bytes_get;
    register_tern_prim "caml_string_unsafe_set" ~ty:int_n ~tz:int_u (fun x y z ->
        seq (Memory.bytes_set x y z) Value.unit);
    register_tern_prim "caml_bytes_unsafe_set" ~ty:int_n ~tz:int_u (fun x y z ->
        seq (Memory.bytes_set x y z) Value.unit);
    let bytes_get context x y =
      seq
        (let* cond = Arith.uge y (Memory.bytes_length x) in
         instr (W.Br_if (label_index context bound_error_pc, cond)))
        (Memory.bytes_get x y)
    in
    register_bin_prim_ctx "caml_string_get" ~ty:int_n ~ret_typ:int_n bytes_get;
    register_bin_prim_ctx "caml_bytes_get" ~ty:int_n ~ret_typ:int_n bytes_get;
    let bytes_set context x y z =
      seq
        (let* cond = Arith.uge y (Memory.bytes_length x) in
         let* () = instr (W.Br_if (label_index context bound_error_pc, cond)) in
         Memory.bytes_set x y z)
        Value.unit
    in
    register_tern_prim_ctx "caml_string_set" ~ty:int_n ~tz:int_u bytes_set;
    register_tern_prim_ctx "caml_bytes_set" ~ty:int_n ~tz:int_u bytes_set;
    register_un_prim "caml_ml_string_length" `Pure ~ret_typ:int_n (fun x ->
        Memory.bytes_length x);
    register_un_prim "caml_ml_bytes_length" `Pure ~ret_typ:int_n (fun x ->
        Memory.bytes_length x);
    (* Dimensions are nonnegative [i32]; the runtime wraps those that do
       not fit in 31 bits *)
    List.iteri
      ~f:(fun n name ->
        register_un_prim name `Mutator ~ret_typ:int_u (fun x -> Bigarray.dimension n x))
      [ "caml_ba_dim_1"; "caml_ba_dim_2"; "caml_ba_dim_3" ];
    register_arith_bin_prim "%int_add" `Pure ~typ:int_u Value.int_add;
    register_arith_bin_prim "%int_sub" `Pure ~typ:int_u Value.int_sub;
    register_arith_bin_prim "%int_mul" `Pure ~typ:int_u Value.int_mul;
    register_arith_bin_prim "%direct_int_mul" `Pure ~typ:int_u Value.int_mul;
    register_bin_prim
      "%direct_int_div"
      `Pure
      ~tx:int_n
      ~ty:int_n
      ~ret_typ:int_u
      Value.int_div;
    register_bin_prim_ctx
      "%int_div"
      ~tx:int_n
      ~ty:int_n
      ~ret_typ:int_u
      (fun context x y ->
        seq
          (let* cond = Arith.eqz y in
           instr (W.Br_if (label_index context zero_divide_pc, cond)))
          (Value.int_div x y));
    register_arith_bin_prim "%direct_int_mod" `Pure ~typ:int_n Value.int_mod;
    register_bin_prim_ctx
      "%int_mod"
      ~tx:int_n
      ~ty:int_n
      ~ret_typ:int_n
      (fun context x y ->
        seq
          (let* cond = Arith.eqz y in
           instr (W.Br_if (label_index context zero_divide_pc, cond)))
          (Value.int_mod x y));
    register_un_prim "%int_neg" `Pure ~typ:int_u ~ret_typ:int_u Value.int_neg;
    register_arith_bin_prim "%int_or" `Pure ~typ:int_u Value.int_or;
    register_arith_bin_prim "%int_and" `Pure ~typ:int_u Value.int_and;
    register_arith_bin_prim "%int_xor" `Pure ~typ:int_u Value.int_xor;
    register_arith_bin_prim "%int_lsl" `Pure ~typ:int_u Value.int_lsl;
    (* The type analysis refines the type of the result (see
       [Typing.prim_type]) *)
    register_prim
      "%int_lsr"
      `Pure
      ~args:
        (binary_args (fun _ tx _ ->
             ( (match tx with
               | Int (Normalized | Unnormalized) -> int_u
               | _ -> tx)
             , int_u )))
      ~ret_typ:int_u
      (fun ctx _ _ l ->
        match l with
        | [ x; y ] ->
            (* A tagged first operand is untagged here rather than by
               [Lcm]: [Value.int_lsr] masks it, and an untagging followed
               by this masking is a single [i31.get_u]. [Lcm] still
               substitutes an untagged copy when one is available. *)
            let ctx_x =
              match get_type ctx x with
              | Int (Normalized | Unnormalized) -> ctx
              | _ -> { ctx with implicit_conversions = true }
            in
            Value.int_lsr
              (transl_prim_arg ctx_x ~typ:int_u x)
              (transl_prim_arg ctx ~typ:int_u y)
        | _ -> invalid_arity "%int_lsr" l ~expected:2);
    register_bin_prim "%int_asr" `Pure ~tx:int_n ~ty:int_u ~ret_typ:int_n Value.int_asr;
    register_un_prim "%direct_obj_tag" `Pure ~ret_typ:(Int Ref) Memory.tag;
    register_bin_prim_ctx "caml_check_bound" ~ty:int_n (fun context x y ->
        seq
          (let* cond = Arith.uge y (Memory.array_length x) in
           instr (W.Br_if (label_index context bound_error_pc, cond)))
          x);
    register_bin_prim_ctx "caml_check_bound_gen" ~ty:int_n (fun context x y ->
        seq
          (let* cond = Arith.uge y (Memory.gen_array_length x) in
           instr (W.Br_if (label_index context bound_error_pc, cond)))
          x);
    register_bin_prim_ctx "caml_check_bound_float" ~ty:int_n (fun context x y ->
        seq
          (let a = Code.Var.fresh () in
           let* () = store a x in
           let label = label_index context bound_error_pc in
           (* If this is not a float array, it must be the
                      empty array, and the bound check should fail. *)
           let* cond = Arith.eqz (Memory.check_is_float_array (load a)) in
           let* () = instr (W.Br_if (label, cond)) in
           let* cond = Arith.uge y (Memory.float_array_length (load a)) in
           instr (W.Br_if (label, cond)))
          x);
    register_un_prim_ctx
      "caml_checked_int32_to_int"
      ~typ:int32_u
      ~ret_typ:int_n
      (fun context x ->
        let y = Code.Var.fresh () in
        seq
          (let* () = store y x in
           let label = label_index context bound_error_pc in
           let* cond = Arith.((load y lsl const 1l) asr const 1l <> load y) in
           instr (W.Br_if (label, cond)))
          (load y));
    register_un_prim_ctx
      "caml_checked_nativeint_to_int"
      ~typ:nativeint_u
      ~ret_typ:int_n
      (fun context x ->
        let y = Code.Var.fresh () in
        seq
          (let* () = store y x in
           let label = label_index context bound_error_pc in
           let* cond = Arith.((load y lsl const 1l) asr const 1l <> load y) in
           instr (W.Br_if (label, cond)))
          (load y));
    register_un_prim_ctx
      "caml_checked_int64_to_int"
      ~typ:int64_u
      ~ret_typ:int_n
      (fun context x ->
        let y = Code.Var.fresh () in
        seq
          (let* () = store y x in
           let* y = load y in
           let label = label_index context bound_error_pc in
           let cond =
             W.BinOp
               ( I64 Ne
               , y
               , BinOp (I64 (Shr U), BinOp (I64 Shl, y, Const (I64 33L)), Const (I64 33L))
               )
           in
           instr (W.Br_if (label, cond)))
          (let* y = load y in
           return (W.I32WrapI64 y)));
    register_arith_bin_prim "caml_add_float" `Pure ~typ:float_u (fun f g ->
        float_bin_op Add f g);
    register_arith_bin_prim "caml_sub_float" ~typ:float_u `Pure (fun f g ->
        float_bin_op Sub f g);
    register_arith_bin_prim "caml_mul_float" ~typ:float_u `Pure (fun f g ->
        float_bin_op Mul f g);
    register_arith_bin_prim "caml_div_float" ~typ:float_u `Pure (fun f g ->
        float_bin_op Div f g);
    register_arith_bin_prim "caml_copysign_float" `Pure ~typ:float_u (fun f g ->
        float_bin_op CopySign f g);
    register_un_prim "caml_signbit_float" `Pure ~typ:float_u ~ret_typ:int_n (fun f ->
        let* f = f in
        return
          (W.I32WrapI64
             (BinOp (I64 (Shr U), W.UnOp (I64 ReinterpretF, f), W.Const (I64 63L)))));
    register_un_prim "caml_neg_float" `Pure ~typ:float_u ~ret_typ:float_u (fun f ->
        float_un_op Neg f);
    register_un_prim "caml_js_from_float" `Pure ~typ:float_u JavaScript.from_float;
    register_un_prim "caml_js_to_float" `Pure ~ret_typ:float_u JavaScript.to_float;
    register_un_prim "caml_js_to_bool" `Pure ~ret_typ:int_n JavaScript.to_bool;
    register_un_prim "caml_abs_float" `Pure ~typ:float_u ~ret_typ:float_u (fun f ->
        float_un_op Abs f);
    register_un_prim "caml_ceil_float" `Pure ~typ:float_u ~ret_typ:float_u (fun f ->
        float_un_op Ceil f);
    register_un_prim "caml_floor_float" `Pure ~typ:float_u ~ret_typ:float_u (fun f ->
        float_un_op Floor f);
    register_un_prim "caml_trunc_float" `Pure ~typ:float_u ~ret_typ:float_u (fun f ->
        float_un_op Trunc f);
    register_un_prim "caml_sqrt_float" `Pure ~typ:float_u ~ret_typ:float_u (fun f ->
        float_un_op Sqrt f);
    register_bin_prim
      "caml_eq_float"
      `Pure
      ~tx:float_u
      ~ty:float_u
      ~ret_typ:int_n
      (fun f g -> float_bin_op Eq f g);
    register_bin_prim
      "caml_neq_float"
      `Pure
      ~tx:float_u
      ~ty:float_u
      ~ret_typ:int_n
      (fun f g -> float_bin_op Ne f g);
    register_bin_prim
      "caml_ge_float"
      `Pure
      ~tx:float_u
      ~ty:float_u
      ~ret_typ:int_n
      (fun f g -> float_bin_op Ge f g);
    register_bin_prim
      "caml_le_float"
      `Pure
      ~tx:float_u
      ~ty:float_u
      ~ret_typ:int_n
      (fun f g -> float_bin_op Le f g);
    register_bin_prim
      "caml_gt_float"
      `Pure
      ~tx:float_u
      ~ty:float_u
      ~ret_typ:int_n
      (fun f g -> float_bin_op Gt f g);
    register_bin_prim
      "caml_lt_float"
      ~tx:float_u
      ~ty:float_u
      ~ret_typ:int_n
      `Pure
      (fun f g -> float_bin_op Lt f g);
    register_un_prim "caml_int_of_float" `Pure ~typ:float_u ~ret_typ:int_u (fun f ->
        let* f = f in
        return (W.UnOp (I32 (TruncSat (`F64, S)), f)));
    register_un_prim "caml_float_of_int" `Pure ~typ:int_n ~ret_typ:float_u (fun n ->
        let* n = n in
        return (W.UnOp (F64 (Convert (`I32, S)), n)));
    register_un_prim "caml_cos_float" `Pure ~typ:float_u ~ret_typ:float_u Math.cos;
    register_un_prim "caml_sin_float" `Pure ~typ:float_u ~ret_typ:float_u Math.sin;
    register_un_prim "caml_tan_float" `Pure ~typ:float_u ~ret_typ:float_u Math.tan;
    register_un_prim "caml_acos_float" `Pure ~typ:float_u ~ret_typ:float_u Math.acos;
    register_un_prim "caml_asin_float" `Pure ~typ:float_u ~ret_typ:float_u Math.asin;
    register_un_prim "caml_atan_float" `Pure ~typ:float_u ~ret_typ:float_u Math.atan;
    register_arith_bin_prim "caml_atan2_float" `Pure ~typ:float_u Math.atan2;
    register_un_prim "caml_cosh_float" `Pure ~typ:float_u ~ret_typ:float_u Math.cosh;
    register_un_prim "caml_sinh_float" `Pure ~typ:float_u ~ret_typ:float_u Math.sinh;
    register_un_prim "caml_tanh_float" `Pure ~typ:float_u ~ret_typ:float_u Math.tanh;
    register_un_prim "caml_acosh_float" `Pure ~typ:float_u ~ret_typ:float_u Math.acosh;
    register_un_prim "caml_asinh_float" `Pure ~typ:float_u ~ret_typ:float_u Math.asinh;
    register_un_prim "caml_atanh_float" `Pure ~typ:float_u ~ret_typ:float_u Math.atanh;
    register_un_prim "caml_cbrt_float" `Pure ~typ:float_u ~ret_typ:float_u Math.cbrt;
    register_un_prim "caml_exp_float" `Pure ~typ:float_u ~ret_typ:float_u Math.exp;
    register_un_prim "caml_exp2_float" `Pure ~typ:float_u ~ret_typ:float_u Math.exp2;
    register_un_prim "caml_log_float" `Pure ~typ:float_u ~ret_typ:float_u Math.log;
    register_un_prim "caml_expm1_float" `Pure ~typ:float_u ~ret_typ:float_u Math.expm1;
    register_un_prim "caml_log1p_float" `Pure ~typ:float_u ~ret_typ:float_u Math.log1p;
    register_un_prim "caml_log2_float" `Pure ~typ:float_u ~ret_typ:float_u Math.log2;
    register_un_prim "caml_log10_float" `Pure ~typ:float_u ~ret_typ:float_u Math.log10;
    register_arith_bin_prim "caml_power_float" `Pure ~typ:float_u Math.power;
    register_arith_bin_prim "caml_hypot_float" `Pure ~typ:float_u Math.hypot;
    register_arith_bin_prim "caml_fmod_float" `Pure ~typ:float_u Math.fmod;
    register_arith_bin_prim "caml_add_float32" `Pure ~typ:float32_u (fun f g ->
        float32_bin_op Add f g);
    register_arith_bin_prim "caml_sub_float32" `Pure ~typ:float32_u (fun f g ->
        float32_bin_op Sub f g);
    register_arith_bin_prim "caml_mul_float32" `Pure ~typ:float32_u (fun f g ->
        float32_bin_op Mul f g);
    register_arith_bin_prim "caml_div_float32" `Pure ~typ:float32_u (fun f g ->
        float32_bin_op Div f g);
    register_arith_bin_prim
      "caml_copysign_float32_bytecode"
      `Pure
      ~typ:float32_u
      (fun f g -> float32_bin_op CopySign f g);
    register_un_prim
      "caml_signbit_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:int_n
      (fun f ->
        let* f = f in
        Arith.(return (W.UnOp (I32 ReinterpretF, f)) lsr const 31l));
    register_un_prim "caml_neg_float32" `Pure ~typ:float32_u ~ret_typ:float32_u (fun f ->
        float32_un_op Neg f);
    register_un_prim "caml_abs_float32" `Pure ~typ:float32_u ~ret_typ:float32_u (fun f ->
        float32_un_op Abs f);
    register_un_prim
      "caml_ceil_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Ceil f);
    register_un_prim
      "caml_floor_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Floor f);
    register_un_prim
      "caml_trunc_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Trunc f);
    register_un_prim
      "caml_sqrt_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Sqrt f);
    register_bin_prim
      "caml_eq_float32"
      `Pure
      ~tx:float32_u
      ~ty:float32_u
      ~ret_typ:int_n
      (fun f g -> float32_bin_op Eq f g);
    register_bin_prim
      "caml_neq_float32"
      `Pure
      ~tx:float32_u
      ~ty:float32_u
      ~ret_typ:int_n
      (fun f g -> float32_bin_op Ne f g);
    register_bin_prim
      "caml_ge_float32"
      `Pure
      ~tx:float32_u
      ~ty:float32_u
      ~ret_typ:int_n
      (fun f g -> float32_bin_op Ge f g);
    register_bin_prim
      "caml_le_float32"
      `Pure
      ~tx:float32_u
      ~ty:float32_u
      ~ret_typ:int_n
      (fun f g -> float32_bin_op Le f g);
    register_bin_prim
      "caml_gt_float32"
      `Pure
      ~tx:float32_u
      ~ty:float32_u
      ~ret_typ:int_n
      (fun f g -> float32_bin_op Gt f g);
    register_bin_prim
      "caml_lt_float32"
      ~tx:float32_u
      ~ty:float32_u
      ~ret_typ:int_n
      `Pure
      (fun f g -> float32_bin_op Lt f g);
    register_un_prim "caml_int_of_float32" `Pure ~typ:float32_u ~ret_typ:int_u (fun f ->
        let* f = f in
        return (W.UnOp (I32 (TruncSat (`F32, S)), f)));
    register_un_prim "caml_float32_of_int" `Pure ~typ:int_n ~ret_typ:float32_u (fun n ->
        float32_un_op (Convert (`I32, S)) n);
    register_un_prim
      "caml_cos_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.cos);
    register_un_prim
      "caml_sin_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.sin);
    register_un_prim
      "caml_tan_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.tan);
    register_un_prim
      "caml_acos_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.acos);
    register_un_prim
      "caml_asin_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.asin);
    register_un_prim
      "caml_atan_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.atan);
    register_arith_bin_prim
      "caml_atan2_float32_bytecode"
      `Pure
      ~typ:float32_u
      (lift_float_bin_op Math.atan2);
    register_un_prim
      "caml_cosh_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.cosh);
    register_un_prim
      "caml_sinh_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.sinh);
    register_un_prim
      "caml_tanh_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.tanh);
    register_un_prim
      "caml_acosh_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.acosh);
    register_un_prim
      "caml_asinh_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.asinh);
    register_un_prim
      "caml_atanh_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.atanh);
    register_un_prim
      "caml_cbrt_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.cbrt);
    register_un_prim
      "caml_exp_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.exp);
    register_un_prim
      "caml_exp2_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.exp2);
    register_un_prim
      "caml_log_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.log);
    register_un_prim
      "caml_expm1_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.expm1);
    register_un_prim
      "caml_log1p_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.log1p);
    register_un_prim
      "caml_log2_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.log2);
    register_un_prim
      "caml_log10_float32_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (lift_float_un_op Math.log10);
    register_arith_bin_prim
      "caml_power_float32_bytecode"
      `Pure
      ~typ:float32_u
      (lift_float_bin_op Math.power);
    register_arith_bin_prim
      "caml_hypot_float32_bytecode"
      `Pure
      ~typ:float32_u
      (lift_float_bin_op Math.hypot);
    register_arith_bin_prim
      "caml_fmod_float32_bytecode"
      `Pure
      ~typ:float32_u
      (lift_float_bin_op Math.fmod);
    register_un_prim
      "caml_float32_to_bits_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:int32_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I32 ReinterpretF, f)));
    register_un_prim
      "caml_float32_of_bits_bytecode"
      `Pure
      ~typ:int32_u
      ~ret_typ:float32_u
      (fun i -> float32_un_op ReinterpretI i);
    register_un_prim
      "caml_float_of_float32"
      `Pure
      ~typ:float32_u
      ~ret_typ:float_u
      float_of_float32;
    register_un_prim
      "caml_float32_of_float"
      `Pure
      ~typ:float_u
      ~ret_typ:float32_u
      float32_of_float;
    register_un_prim
      "caml_float32_to_int64_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:int64_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I64 (TruncSat (`F32, S)), f)));
    register_un_prim
      "caml_float32_of_int64_bytecode"
      `Pure
      ~typ:int64_u
      ~ret_typ:float32_u
      (fun n -> float32_un_op (Convert (`I64, S)) n);
    register_un_prim
      "caml_simd_cast_float32_int64_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:int64_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I64 (TruncSat (`F32, S)), W.UnOp (F32 Nearest, f))));
    register_un_prim
      "caml_simd_float32_round_current_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Nearest f);
    register_un_prim
      "caml_simd_float32_round_neg_inf_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Floor f);
    register_un_prim
      "caml_simd_float32_round_pos_inf_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Ceil f);
    register_un_prim
      "caml_simd_float32_round_towards_zero_bytecode"
      `Pure
      ~typ:float32_u
      ~ret_typ:float32_u
      (fun f -> float32_un_op Trunc f);
    register_un_prim
      "caml_int32_bits_of_float"
      `Pure
      ~typ:float_u
      ~ret_typ:int32_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I32 ReinterpretF, F32DemoteF64 f)));
    register_un_prim
      "caml_int32_float_of_bits"
      `Pure
      ~typ:int32_u
      ~ret_typ:float_u
      (fun i ->
        let* i = i in
        return (W.F64PromoteF32 (UnOp (F32 ReinterpretI, i))));
    register_un_prim "caml_int32_of_float" `Pure ~typ:float_u ~ret_typ:int32_u (fun f ->
        let* f = f in
        return (W.UnOp (I32 (TruncSat (`F64, S)), f)));
    register_un_prim "caml_int32_to_float" `Pure ~typ:int32_u ~ret_typ:float_u (fun n ->
        let* n = n in
        return (W.UnOp (F64 (Convert (`I32, S)), n)));
    register_un_prim "caml_int32_neg" `Pure ~typ:int32_u ~ret_typ:int32_u (fun i ->
        let* i = i in
        return (W.BinOp (I32 Sub, Const (I32 0l), i)));
    register_arith_bin_prim "caml_int32_add" `Pure ~typ:int32_u (fun i j ->
        int32_bin_op Add i j);
    register_arith_bin_prim "caml_int32_sub" `Pure ~typ:int32_u (fun i j ->
        int32_bin_op Sub i j);
    register_arith_bin_prim "caml_int32_mul" `Pure ~typ:int32_u (fun i j ->
        int32_bin_op Mul i j);
    register_arith_bin_prim "caml_int32_and" `Pure ~typ:int32_u (fun i j ->
        int32_bin_op And i j);
    register_arith_bin_prim "caml_int32_or" `Pure ~typ:int32_u (fun i j ->
        int32_bin_op Or i j);
    register_arith_bin_prim "caml_int32_xor" `Pure ~typ:int32_u (fun i j ->
        int32_bin_op Xor i j);
    register_bin_prim_ctx
      "caml_int32_div"
      ~tx:int32_u
      ~ty:int32_u
      ~ret_typ:int32_u
      (fun context i j ->
        let res = Var.fresh () in
        (*ZZZ Can we do better?*)
        let i' = Var.fresh () in
        let j' = Var.fresh () in
        seq
          (let* () = store ~typ:I32 j' j in
           let* () =
             let* j = load j' in
             instr (W.Br_if (label_index context zero_divide_pc, W.UnOp (I32 Eqz, j)))
           in
           let* () = store ~typ:I32 i' i in
           if_
             { params = []; result = [] }
             Arith.(
               (let* j = load j' in
                return (W.BinOp (I32 Eq, j, Const (I32 (-1l)))))
               land let* i = load i' in
                    return (W.BinOp (I32 Eq, i, Const (I32 Int32.min_int))))
             (store ~always:true ~typ:I32 res (return (W.Const (I32 Int32.min_int))))
             (store
                ~always:true
                ~typ:I32
                res
                (let* i = load i' in
                 let* j = load j' in
                 return (W.BinOp (I32 (Div S), i, j)))))
          (load res));
    register_bin_prim_ctx
      "caml_int32_mod"
      ~tx:int32_u
      ~ty:int32_u
      ~ret_typ:int32_u
      (fun context i j ->
        let j' = Var.fresh () in
        seq
          (let* () = store ~typ:I32 j' j in
           let* j = load j' in
           instr (W.Br_if (label_index context zero_divide_pc, W.UnOp (I32 Eqz, j))))
          (let* i = i in
           let* j = load j' in
           return (W.BinOp (I32 (Rem S), i, j))));
    register_bin_prim
      "caml_int32_shift_left"
      `Pure
      ~tx:int32_u
      ~ty:int_u
      ~ret_typ:int32_u
      (fun i j -> int32_bin_op Shl i j);
    register_bin_prim
      "caml_int32_shift_right"
      `Pure
      ~tx:int32_u
      ~ty:int_u
      ~ret_typ:int32_u
      (fun i j -> int32_bin_op (Shr S) i j);
    register_bin_prim
      "caml_int32_shift_right_unsigned"
      `Pure
      ~tx:int32_u
      ~ty:int_u
      ~ret_typ:int32_u
      (fun i j -> int32_bin_op (Shr U) i j);
    register_un_prim "caml_int32_to_int" `Pure ~typ:int32_u ~ret_typ:int_u Fun.id;
    register_un_prim "caml_int32_of_int" `Pure ~typ:int_n ~ret_typ:int32_u Fun.id;
    register_un_prim
      "caml_nativeint_of_int32"
      `Pure
      ~typ:int32_u
      ~ret_typ:nativeint_u
      Fun.id;
    register_un_prim
      "caml_nativeint_to_int32"
      `Pure
      ~typ:nativeint_u
      ~ret_typ:int32_u
      Fun.id;
    register_un_prim
      "caml_int64_bits_of_float"
      `Pure
      ~typ:float_u
      ~ret_typ:int64_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I64 ReinterpretF, f)));
    register_un_prim
      "caml_int64_float_of_bits"
      `Pure
      ~typ:int64_u
      ~ret_typ:float_u
      (fun i ->
        let* i = i in
        return (W.UnOp (F64 ReinterpretI, i)));
    register_un_prim "caml_int64_of_float" `Pure ~typ:float_u ~ret_typ:int64_u (fun f ->
        let* f = f in
        return (W.UnOp (I64 (TruncSat (`F64, S)), f)));
    register_un_prim "caml_int64_to_float" `Pure ~typ:int64_u ~ret_typ:float_u (fun n ->
        let* n = n in
        return (W.UnOp (F64 (Convert (`I64, S)), n)));
    register_un_prim "caml_int64_neg" `Pure ~typ:int64_u ~ret_typ:int64_u (fun i ->
        let* i = i in
        return (W.BinOp (I64 Sub, Const (I64 0L), i)));
    register_arith_bin_prim "caml_int64_add" `Pure ~typ:int64_u (fun i j ->
        int64_bin_op Add i j);
    register_arith_bin_prim "caml_int64_sub" `Pure ~typ:int64_u (fun i j ->
        int64_bin_op Sub i j);
    register_arith_bin_prim "caml_int64_mul" `Pure ~typ:int64_u (fun i j ->
        int64_bin_op Mul i j);
    register_arith_bin_prim "caml_int64_and" `Pure ~typ:int64_u (fun i j ->
        int64_bin_op And i j);
    register_arith_bin_prim "caml_int64_or" `Pure ~typ:int64_u (fun i j ->
        int64_bin_op Or i j);
    register_arith_bin_prim "caml_int64_xor" `Pure ~typ:int64_u (fun i j ->
        int64_bin_op Xor i j);
    register_bin_prim_ctx
      "caml_int64_div"
      ~tx:int64_u
      ~ty:int64_u
      ~ret_typ:int64_u
      (fun context i j ->
        let res = Var.fresh () in
        (*ZZZ Can we do better?*)
        let i' = Var.fresh () in
        let j' = Var.fresh () in
        seq
          (let* () = store ~typ:I64 j' j in
           let* () =
             let* j = load j' in
             instr (W.Br_if (label_index context zero_divide_pc, W.UnOp (I64 Eqz, j)))
           in
           let* () = store ~typ:I64 i' i in
           if_
             { params = []; result = [] }
             Arith.(
               (let* j = load j' in
                return (W.BinOp (I64 Eq, j, Const (I64 (-1L)))))
               land let* i = load i' in
                    return (W.BinOp (I64 Eq, i, Const (I64 Int64.min_int))))
             (store ~always:true ~typ:I64 res (return (W.Const (I64 Int64.min_int))))
             (store
                ~always:true
                ~typ:I64
                res
                (let* i = load i' in
                 let* j = load j' in
                 return (W.BinOp (I64 (Div S), i, j)))))
          (load res));
    register_bin_prim_ctx
      "caml_int64_mod"
      ~tx:int64_u
      ~ty:int64_u
      ~ret_typ:int64_u
      (fun context i j ->
        let j' = Var.fresh () in
        seq
          (let* () = store ~typ:I64 j' j in
           let* j = load j' in
           instr (W.Br_if (label_index context zero_divide_pc, W.UnOp (I64 Eqz, j))))
          (let* i = i in
           let* j = load j' in
           return (W.BinOp (I64 (Rem S), i, j))));
    register_bin_prim
      "caml_int64_shift_left"
      `Pure
      ~tx:int64_u
      ~ty:int_u
      ~ret_typ:int64_u
      (fun i j -> int64_shift_op Shl i j);
    register_bin_prim
      "caml_int64_shift_right"
      `Pure
      ~tx:int64_u
      ~ty:int_u
      ~ret_typ:int64_u
      (fun i j -> int64_shift_op (Shr S) i j);
    register_bin_prim
      "caml_int64_shift_right_unsigned"
      ~tx:int64_u
      ~ty:int_u
      ~ret_typ:int64_u
      `Pure
      (fun i j -> int64_shift_op (Shr U) i j);
    register_un_prim "caml_int64_to_int" `Pure ~typ:int64_u ~ret_typ:int_u (fun i ->
        let* i = i in
        return (W.I32WrapI64 i));
    register_un_prim "caml_int64_of_int" `Pure ~typ:int_n ~ret_typ:int64_u (fun i ->
        let* i = i in
        return
          (match i with
          | Const (I32 i) -> W.Const (I64 (Int64.of_int32 i))
          | _ -> W.I64ExtendI32 (S, i)));
    register_un_prim "caml_int64_to_int32" `Pure ~typ:int64_u ~ret_typ:int32_u (fun i ->
        let* i = i in
        return (W.I32WrapI64 i));
    register_un_prim "caml_int64_of_int32" `Pure ~typ:int32_u ~ret_typ:int64_u (fun i ->
        let* i = i in
        return (W.I64ExtendI32 (S, i)));
    register_un_prim
      "caml_int64_to_nativeint"
      `Pure
      ~typ:int64_u
      ~ret_typ:nativeint_u
      (fun i ->
        let* i = i in
        return (W.I32WrapI64 i));
    register_un_prim
      "caml_int64_of_nativeint"
      `Pure
      ~typ:nativeint_u
      ~ret_typ:int64_u
      (fun i ->
        let* i = i in
        return (W.I64ExtendI32 (S, i)));
    register_un_prim
      "caml_nativeint_bits_of_float"
      `Pure
      ~typ:float_u
      ~ret_typ:nativeint_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I32 ReinterpretF, F32DemoteF64 f)));
    register_un_prim
      "caml_nativeint_float_of_bits"
      `Pure
      ~typ:nativeint_u
      ~ret_typ:float_u
      (fun i ->
        let* i = i in
        return (W.F64PromoteF32 (UnOp (I32 ReinterpretF, i))));
    register_un_prim
      "caml_nativeint_of_float"
      `Pure
      ~typ:float_u
      ~ret_typ:nativeint_u
      (fun f ->
        let* f = f in
        return (W.UnOp (I32 (TruncSat (`F64, S)), f)));
    register_un_prim
      "caml_nativeint_to_float"
      `Pure
      ~typ:nativeint_u
      ~ret_typ:float_u
      (fun n ->
        let* n = n in
        return (W.UnOp (F64 (Convert (`I32, S)), n)));
    register_un_prim
      "caml_nativeint_neg"
      `Pure
      ~typ:nativeint_u
      ~ret_typ:nativeint_u
      (fun i ->
        let* i = i in
        return (W.BinOp (I32 Sub, Const (I32 0l), i)));
    register_arith_bin_prim "caml_nativeint_add" `Pure ~typ:nativeint_u (fun i j ->
        nativeint_bin_op Add i j);
    register_arith_bin_prim "caml_nativeint_sub" `Pure ~typ:nativeint_u (fun i j ->
        nativeint_bin_op Sub i j);
    register_arith_bin_prim "caml_nativeint_mul" `Pure ~typ:nativeint_u (fun i j ->
        nativeint_bin_op Mul i j);
    register_arith_bin_prim "caml_nativeint_and" `Pure ~typ:nativeint_u (fun i j ->
        nativeint_bin_op And i j);
    register_arith_bin_prim "caml_nativeint_or" `Pure ~typ:nativeint_u (fun i j ->
        nativeint_bin_op Or i j);
    register_arith_bin_prim "caml_nativeint_xor" `Pure ~typ:nativeint_u (fun i j ->
        nativeint_bin_op Xor i j);
    register_bin_prim_ctx
      "caml_nativeint_div"
      ~tx:nativeint_u
      ~ty:nativeint_u
      ~ret_typ:nativeint_u
      (fun context i j ->
        let res = Var.fresh () in
        (*ZZZ Can we do better?*)
        let i' = Var.fresh () in
        let j' = Var.fresh () in
        seq
          (let* () = store ~typ:I32 j' j in
           let* () =
             let* j = load j' in
             instr (W.Br_if (label_index context zero_divide_pc, W.UnOp (I32 Eqz, j)))
           in
           let* () = store ~typ:I32 i' i in
           if_
             { params = []; result = [] }
             Arith.(
               (let* j = load j' in
                return (W.BinOp (I32 Eq, j, Const (I32 (-1l)))))
               land let* i = load i' in
                    return (W.BinOp (I32 Eq, i, Const (I32 Int32.min_int))))
             (store ~always:true ~typ:I32 res (return (W.Const (I32 Int32.min_int))))
             (store
                ~always:true
                ~typ:I32
                res
                (let* i = load i' in
                 let* j = load j' in
                 return (W.BinOp (I32 (Div S), i, j)))))
          (load res));
    register_bin_prim_ctx
      "caml_nativeint_mod"
      ~tx:nativeint_u
      ~ty:nativeint_u
      ~ret_typ:nativeint_u
      (fun context i j ->
        let j' = Var.fresh () in
        seq
          (let* () = store ~typ:I32 j' j in
           let* j = load j' in
           instr (W.Br_if (label_index context zero_divide_pc, W.UnOp (I32 Eqz, j))))
          (let* i = i in
           let* j = load j' in
           return (W.BinOp (I32 (Rem S), i, j))));
    register_bin_prim
      "caml_nativeint_shift_left"
      `Pure
      ~tx:nativeint_u
      ~ty:int_u
      ~ret_typ:nativeint_u
      (fun i j -> nativeint_bin_op Shl i j);
    register_bin_prim
      "caml_nativeint_shift_right"
      `Pure
      ~tx:nativeint_u
      ~ty:int_u
      ~ret_typ:nativeint_u
      (fun i j -> nativeint_bin_op (Shr S) i j);
    register_bin_prim
      "caml_nativeint_shift_right_unsigned"
      `Pure
      ~tx:nativeint_u
      ~ty:int_u
      ~ret_typ:nativeint_u
      (fun i j -> nativeint_bin_op (Shr U) i j);
    register_un_prim "caml_nativeint_to_int" `Pure ~typ:nativeint_u ~ret_typ:int_u Fun.id;
    register_un_prim "caml_nativeint_of_int" `Pure ~typ:int_n ~ret_typ:nativeint_u Fun.id;
    register_arith_bin_prim "caml_int_compare" `Pure ~typ:int_n (fun i j ->
        Arith.((j < i) - (i < j)));
    (* Bit counting over the 31 bits of an integer. The top bit of the
       unnormalized argument is shifted out or overwritten; as in the
       OCaml runtime, the bit set by clz and ctz bounds the count by 31. *)
    register_un_prim "caml_int_clz" `Pure ~typ:int_u ~ret_typ:int_n (fun x ->
        let* x = x in
        return
          (W.UnOp
             ( I32 Clz
             , W.BinOp (I32 Or, W.BinOp (I32 Shl, x, Const (I32 1l)), Const (I32 1l)) )));
    register_un_prim "caml_int_ctz" `Pure ~typ:int_u ~ret_typ:int_n (fun x ->
        let* x = x in
        return (W.UnOp (I32 Ctz, W.BinOp (I32 Or, x, Const (I32 Int32.min_int)))));
    register_un_prim "caml_int_popcount" `Pure ~typ:int_u ~ret_typ:int_n (fun x ->
        let* x = x in
        return (W.UnOp (I32 Popcnt, W.BinOp (I32 Shl, x, Const (I32 1l)))));
    (* The runtime function has a fixed signature (no parameters), but
       this primitive stands in for externals of varying arity. We bridge
       the two by dropping the call site's arguments and invoking the
       runtime function with none -- it always traps, so they are
       unused. *)
    register_prim "caml_no_bytecode_impl" ~args:Values `Mutator (fun _ _ _ _ ->
        let* f =
          register_import ~name:"caml_no_bytecode_impl" (Fun { params = []; result = [] })
        in
        let* () = instr (W.CallInstr (f, [])) in
        let* () = instr W.Unreachable in
        return (W.RefI31 (Const (I32 0l))));
    register_prim "%js_array" ~args:Values `Pure (fun ctx _ _ l ->
        Memory.allocate ~tag:0 (expression_list (fun x -> transl_prim_arg ctx x) l));
    register_comparison
      "caml_greaterthan"
      ~int_types:int_comparison_types
      (Gt S)
      Gt
      (fun ctx x y -> translate_int_comparison ctx (fun y x -> Arith.(x < y)) x y);
    register_comparison
      "caml_greaterequal"
      ~int_types:int_comparison_types
      (Ge S)
      Ge
      (fun ctx x y -> translate_int_comparison ctx (fun y x -> Arith.(x <= y)) x y);
    register_comparison
      "caml_lessthan"
      ~int_types:int_comparison_types
      (Lt S)
      Lt
      (fun ctx x y -> translate_int_comparison ctx Arith.( < ) x y);
    register_comparison
      "caml_lessequal"
      ~int_types:int_comparison_types
      (Le S)
      Le
      (fun ctx x y -> translate_int_comparison ctx Arith.( <= ) x y);
    register_comparison "caml_equal" ~int_types:int_equality_types Eq Eq (fun ctx x y ->
        translate_int_equality ctx ~int_only:true ~negate:false x y);
    register_comparison
      "caml_notequal"
      ~int_types:int_equality_types
      Ne
      Ne
      (fun ctx x y -> translate_int_equality ctx ~int_only:true ~negate:true x y);
    let compare_types _ (tx : Typing.typ) (ty : Typing.typ) : Typing.typ * Typing.typ =
      match tx, ty with
      | Int _, Int _ -> int_n, int_n
      | Number (Int32, _), Number (Int32, _) -> int32_u, int32_u
      | Number (Nativeint, _), Number (Nativeint, _) -> nativeint_u, nativeint_u
      | Number (Int64, _), Number (Int64, _) -> int64_u, int64_u
      | Number (Float, _), Number (Float, _) -> float_u, float_u
      | _ -> Top, Top
    in
    register_prim
      "caml_compare"
      `Mutator
      ~args:(binary_args compare_types)
      ~ret_typ:int_n
      (fun ctx _ _ l ->
        match l with
        | [ x; y ] -> (
            let tx, ty = compare_types () (get_type ctx x) (get_type ctx y) in
            let x' = transl_prim_arg ctx ~typ:tx x in
            let y' = transl_prim_arg ctx ~typ:ty y in
            let call name (typ : W.value_type) =
              let* f =
                register_import ~name (Fun { W.params = [ typ; typ ]; result = [ I32 ] })
              in
              let* x' = x' in
              let* y' = y' in
              return (W.Call (f, [ x'; y' ]))
            in
            match tx with
            | Int _ -> Arith.((y' < x') - (x' < y'))
            | Number ((Int32 | Nativeint), _) -> call "caml_int32_compare" I32
            | Number (Int64, _) -> call "caml_int64_compare" I64
            | Number (Float, _) -> call "caml_float_compare" F64
            | _ -> call "caml_compare" Type.value)
        | _ -> invalid_arity "caml_compare" l ~expected:2);
    (* A bigarray access is specialized when the kind and layout of the
       bigarray are known, from the hint or from its type. Its indices are
       then untagged integers and the element is in its own
       representation. *)
    let bigarray_access (hint : Optimization_hint.ccall option) (ta : Typing.typ) =
      match hint, ta with
      | Some (Hint_bigarray { unsafe; kind; layout }), _
      | _, Bigarray { unsafe; kind; layout } -> Some (unsafe, kind, layout)
      | _ -> None
    in
    let bigarray_args ~set =
      Typing.Computed
        (fun ~hint ~info:_ args ->
          match args with
          | (_, ta) :: rem -> (
              match bigarray_access hint ta with
              | Some (_, kind, _) ->
                  let n = List.length rem in
                  Typing.Top
                  :: List.mapi
                       ~f:(fun i _ ->
                         if set && i = n - 1
                         then Typing.bigarray_element_type kind
                         else int_n)
                       rem
              | None -> List.map ~f:(fun _ -> Typing.Top) args)
          | [] -> [])
    in
    (* A generic bigarray access is specialized when the kind and layout of
       the bigarray are known from its type, and the indices are a block
       built in place, which gives their number. [indices] may be a fresh
       variable created by [Lcm] after the global flow analysis has run. *)
    let generic_bigarray_access ~(info : Global_flow.info) (ta : Typing.typ) indices =
      match ta, indices with
      | Bigarray { kind; layout; _ }, Pv indices
        when Var.idx indices < Array.length info.info_defs -> (
          match info.info_defs.(Var.idx indices) with
          | Expr (Block (_, l, _, _, _)) -> Some (kind, layout, indices, Array.length l)
          | Expr _ | Phi _ -> None)
      | _, (Pv _ | Pc _) -> None
    in
    let bigarray_generic_access ~ctx ta indices =
      match
        generic_bigarray_access ~info:ctx.global_flow_info (get_type ctx ta) indices
      with
      | Some (kind, layout, indices, n) ->
          Some
            ( kind
            , layout
            , List.init ~len:n ~f:(fun i ->
                  Conv.untag
                    (Memory.array_get (load indices) (Arith.const (Int32.of_int i)))) )
      | None -> None
    in
    (* The type of a generic bigarray does not give its number of
       dimensions: when it does not match the number of indices, the
       runtime function [generic] raises. *)
    let check_num_dims ~ctx ta indices generic =
      if_
        { params = []; result = [] }
        Arith.(
          Bigarray.num_dims (transl_prim_arg ctx ta)
          <> const (Int32.of_int (List.length indices)))
        (let* () = drop generic in
         instr W.Unreachable)
        (return ())
    in
    let caml_ba_get ~ctx ~context ~unsafe ~kind ~layout ta indices =
      let ta' = transl_prim_arg ctx ta in
      Bigarray.get
        ~bound_error_index:
          (if unsafe then None else Some (label_index context bound_error_pc))
        ~kind
        ~layout
        ta'
        ~indices
    in
    let caml_ba_get_n ~ctx ~context ~hint ta indices =
      match bigarray_access hint (get_type ctx ta) with
      | Some (unsafe, kind, layout) ->
          let indices = List.map ~f:(fun i -> transl_prim_arg ctx ~typ:int_n i) indices in
          caml_ba_get ~ctx ~context ~unsafe ~kind ~layout ta indices
      | _ ->
          let n = List.length indices in
          let* f =
            register_import
              ~name:(Printf.sprintf "caml_ba_get_%d" n)
              (Fun (Type.primitive_type (n + 1)))
          in
          let* ta' = transl_prim_arg ctx ta in
          let* indices' = expression_list (transl_prim_arg ctx) indices in
          return (W.Call (f, ta' :: indices'))
    in
    register_prim
      "caml_ba_get_1"
      `Mutator
      ~args:(bigarray_args ~set:false)
      (fun ctx context hint l ->
        match l with
        | [ ta; i ] -> caml_ba_get_n ~ctx ~context ~hint ta [ i ]
        | _ -> invalid_arity "caml_ba_get_1" l ~expected:2);
    register_prim
      "caml_ba_get_2"
      `Mutator
      ~args:(bigarray_args ~set:false)
      (fun ctx context hint l ->
        match l with
        | [ ta; i; j ] -> caml_ba_get_n ~ctx ~context ~hint ta [ i; j ]
        | _ -> invalid_arity "caml_ba_get_2" l ~expected:3);
    register_prim
      "caml_ba_get_3"
      `Mutator
      ~args:(bigarray_args ~set:false)
      (fun ctx context hint l ->
        match l with
        | [ ta; i; j; k ] -> caml_ba_get_n ~ctx ~context ~hint ta [ i; j; k ]
        | _ -> invalid_arity "caml_ba_get_3" l ~expected:4);
    register_prim "caml_ba_get_generic" `Mutator ~args:Values (fun ctx context _ l ->
        match l with
        | [ ta; indices ] -> (
            let generic () =
              let* f =
                register_import ~name:"caml_ba_get_generic" (Fun (Type.primitive_type 2))
              in
              let* ta' = transl_prim_arg ctx ta in
              let* indices' = transl_prim_arg ctx indices in
              return (W.Call (f, [ ta'; indices' ]))
            in
            match bigarray_generic_access ~ctx ta indices with
            | Some (kind, layout, indices) ->
                seq
                  (check_num_dims ~ctx ta indices (generic ()))
                  (caml_ba_get ~ctx ~context ~unsafe:false ~kind ~layout ta indices)
            | _ -> generic ())
        | _ -> invalid_arity "caml_ba_get_generic" l ~expected:2);
    let caml_ba_float32_get_n ~ctx ~context ta indices =
      match get_type ctx ta with
      | Bigarray { unsafe; layout; _ } ->
          let indices = List.map ~f:(fun i -> transl_prim_arg ctx ~typ:int_n i) indices in
          caml_ba_get ~ctx ~context ~unsafe ~kind:Float32_t ~layout ta indices
      | _ ->
          let n = List.length indices in
          let* f =
            register_import
              ~name:(Printf.sprintf "caml_ba_float32_get_%d" n)
              (Fun
                 { W.params =
                     Type.value :: List.init ~len:n ~f:(fun _ : W.value_type -> I32)
                 ; result = [ F32 ]
                 })
          in
          let* ta' = transl_prim_arg ctx ta in
          let* indices' = expression_list (transl_prim_arg ctx ~typ:int_n) indices in
          return (W.Call (f, ta' :: indices'))
    in
    register_prim
      "caml_ba_float32_get_1"
      `Mutator
      ~args:(Typed [ Top; int_n ])
      ~ret_typ:float32_u
      (fun ctx context _ l ->
        match l with
        | [ ta; i ] -> caml_ba_float32_get_n ~ctx ~context ta [ i ]
        | _ -> invalid_arity "caml_ba_float32_get_1" l ~expected:2);
    register_prim
      "caml_ba_float32_get_2"
      `Mutator
      ~args:(Typed [ Top; int_n; int_n ])
      ~ret_typ:float32_u
      (fun ctx context _ l ->
        match l with
        | [ ta; i; j ] -> caml_ba_float32_get_n ~ctx ~context ta [ i; j ]
        | _ -> invalid_arity "caml_ba_float32_get_2" l ~expected:3);
    register_prim
      "caml_ba_float32_get_3"
      `Mutator
      ~args:(Typed [ Top; int_n; int_n; int_n ])
      ~ret_typ:float32_u
      (fun ctx context _ l ->
        match l with
        | [ ta; i; j; k ] -> caml_ba_float32_get_n ~ctx ~context ta [ i; j; k ]
        | _ -> invalid_arity "caml_ba_float32_get_3" l ~expected:4);
    let caml_ba_set ~ctx ~context ~unsafe ~kind ~layout ta indices v =
      let ta' = transl_prim_arg ctx ta in
      let v' = transl_prim_arg ctx ~typ:(Typing.bigarray_element_type kind) v in
      Bigarray.set
        ~bound_error_index:
          (if unsafe then None else Some (label_index context bound_error_pc))
        ~kind
        ~layout
        ta'
        ~indices
        v'
    in
    let caml_ba_set_n ~ctx ~context ~hint ta indices v =
      match bigarray_access hint (get_type ctx ta) with
      | Some (unsafe, kind, layout) ->
          let indices = List.map ~f:(fun i -> transl_prim_arg ctx ~typ:int_n i) indices in
          caml_ba_set ~ctx ~context ~unsafe ~kind ~layout ta indices v
      | _ ->
          let n = List.length indices in
          let* f =
            register_import
              ~name:(Printf.sprintf "caml_ba_set_%d" n)
              (Fun (Type.primitive_type (n + 2)))
          in
          let* ta' = transl_prim_arg ctx ta in
          let* indices' = expression_list (transl_prim_arg ctx) indices in
          let* v' = transl_prim_arg ctx v in
          return (W.Call (f, ta' :: (indices' @ [ v' ])))
    in
    register_prim
      "caml_ba_set_1"
      `Mutator
      ~args:(bigarray_args ~set:true)
      (fun ctx context hint l ->
        match l with
        | [ ta; i; v ] -> caml_ba_set_n ~ctx ~context ~hint ta [ i ] v
        | _ -> invalid_arity "caml_ba_set_1" l ~expected:3);
    register_prim
      "caml_ba_set_2"
      `Mutator
      ~args:(bigarray_args ~set:true)
      (fun ctx context hint l ->
        match l with
        | [ ta; i; j; v ] -> caml_ba_set_n ~ctx ~context ~hint ta [ i; j ] v
        | _ -> invalid_arity "caml_ba_set_2" l ~expected:4);
    register_prim
      "caml_ba_set_3"
      `Mutator
      ~args:(bigarray_args ~set:true)
      (fun ctx context hint l ->
        match l with
        | [ ta; i; j; k; v ] -> caml_ba_set_n ~ctx ~context ~hint ta [ i; j; k ] v
        | _ -> invalid_arity "caml_ba_set_3" l ~expected:5);
    register_prim
      "caml_ba_set_generic"
      `Mutator
      ~args:
        (Computed
           (fun ~hint:_ ~info args ->
             match args with
             | [ (_, ta); (indices, _); _ ] ->
                 [ Top
                 ; Top
                 ; (match generic_bigarray_access ~info ta indices with
                   | Some (kind, _, _, _) -> Typing.bigarray_element_type kind
                   | None -> Top)
                 ]
             | _ -> List.map ~f:(fun _ -> Typing.Top) args))
      (fun ctx context _ l ->
        match l with
        | [ ta; indices; v ] -> (
            let generic ctx =
              let* f =
                register_import ~name:"caml_ba_set_generic" (Fun (Type.primitive_type 3))
              in
              let* ta' = transl_prim_arg ctx ta in
              let* indices' = transl_prim_arg ctx indices in
              let* v' = transl_prim_arg ctx v in
              return (W.Call (f, [ ta'; indices'; v' ]))
            in
            match bigarray_generic_access ~ctx ta indices with
            | Some (kind, layout, indices) ->
                seq
                  (check_num_dims
                     ~ctx
                     ta
                     indices
                     (* Only called to raise an exception: the element is
                        boxed there *)
                     (generic { ctx with implicit_conversions = true }))
                  (caml_ba_set ~ctx ~context ~unsafe:false ~kind ~layout ta indices v)
            | _ -> generic ctx)
        | _ -> invalid_arity "caml_ba_set_generic" l ~expected:3);
    let caml_ba_float32_set_n ~ctx ~context ta indices v =
      match get_type ctx ta with
      | Bigarray { unsafe; layout; _ } ->
          let indices = List.map ~f:(fun i -> transl_prim_arg ctx ~typ:int_n i) indices in
          caml_ba_set ~ctx ~context ~unsafe ~kind:Float32_t ~layout ta indices v
      | _ ->
          let n = List.length indices in
          let* f =
            register_import
              ~name:(Printf.sprintf "caml_ba_float32_set_%d" n)
              (Fun
                 { W.params =
                     (Type.value :: List.init ~len:n ~f:(fun _ : W.value_type -> I32))
                     @ [ F32 ]
                 ; result = [ Type.value ]
                 })
          in
          let* ta' = transl_prim_arg ctx ta in
          let* indices' = expression_list (transl_prim_arg ctx ~typ:int_n) indices in
          let* v' = transl_prim_arg ctx ~typ:float32_u v in
          return (W.Call (f, ta' :: (indices' @ [ v' ])))
    in
    register_prim
      "caml_ba_float32_set_1"
      `Mutator
      ~args:(Typed [ Top; int_n; float32_u ])
      ~unbox:true
      (fun ctx context _ l ->
        match l with
        | [ ta; i; v ] -> caml_ba_float32_set_n ~ctx ~context ta [ i ] v
        | _ -> invalid_arity "caml_ba_float32_set_1" l ~expected:3);
    register_prim
      "caml_ba_float32_set_2"
      `Mutator
      ~args:(Typed [ Top; int_n; int_n; float32_u ])
      ~unbox:true
      (fun ctx context _ l ->
        match l with
        | [ ta; i; j; v ] -> caml_ba_float32_set_n ~ctx ~context ta [ i; j ] v
        | _ -> invalid_arity "caml_ba_float32_set_2" l ~expected:4);
    register_prim
      "caml_ba_float32_set_3"
      `Mutator
      ~args:(Typed [ Top; int_n; int_n; int_n; float32_u ])
      ~unbox:true
      (fun ctx context _ l ->
        match l with
        | [ ta; i; j; k; v ] -> caml_ba_float32_set_n ~ctx ~context ta [ i; j; k ] v
        | _ -> invalid_arity "caml_ba_float32_set_3" l ~expected:5);
    register_un_prim "caml_is_null" `Pure ~ret_typ:int_n (fun x ->
        let* x = x in
        let* null =
          register_import ~name:"null" (Global { mut = false; typ = Type.value })
        in
        return (W.RefEq (x, GlobalGet null)))

  let unboxed_type ty : W.value_type option =
    match ty with
    | Typing.Int (Normalized | Unnormalized) | Number ((Int32 | Nativeint), Unboxed) ->
        Some I32
    | Number (Int64, Unboxed) -> Some I64
    | Number (Float, Unboxed) -> Some F64
    | Number (Float32, Unboxed) -> Some F32
    | _ -> None

  let box_number_if_needed ctx x e =
    match Typing.var_type ctx.types x with
    | Number (n, Boxed) as into -> convert ~from:(Number (n, Unboxed)) ~into e
    | _ -> e

  let exception_name = "ocaml_exception"

  let exception_handler_pc = -3

  let caml_exception_global =
    register_import
      ~import_module:"env"
      ~name:"caml_exception"
      (Global { mut = true; typ = Type.value })

  (* Read the pending exception and clear the global, so that the
     exception does not remain reachable. *)
  let take_exception =
    let* exn = caml_exception_global in
    let x = Var.fresh () in
    let* () = store ~always:true x (return (W.GlobalGet exn)) in
    let* unit = Value.unit in
    let* () = instr (GlobalSet (exn, unit)) in
    load x

  (* Whether a call site may be a direct call to a raising function,
     which then needs an exception handler label. The analysis only
     makes raising the functions called directly at such call sites. *)
  let may_call_raising_function ctx f exact =
    Var.Hashtbl.length ctx.raising_funcs > 0
    &&
    match
      Call_graph_analysis.known_callee
        ctx.global_flow_info
        ctx.fun_info
        ~wrappable:(fun _ -> true)
        exact
        f
    with
    | Some g -> Var.Hashtbl.mem ctx.raising_funcs g
    | None -> false

  (* A call to function [f]. With [direct], the arguments have the
     types of the parameters of [f], and the result the return type
     of [f], so the function is called directly rather than through its
     wrapper. Otherwise, the arguments are boxed, and so is the result
     when the function is wrapped. *)
  let known_call ctx context ~direct f args closure =
    let args = args @ [ closure ] in
    let wrapper = Var.Hashtbl.find_opt ctx.wrapped_funcs f in
    let wrapped = Option.map ~f:(fun w -> w.body) wrapper in
    let raising = Var.Hashtbl.mem ctx.raising_funcs f in
    if
      match wrapper with
      | Some { boxed_params; _ } ->
          (* When the parameters are boxed, the wrapper of a raising
             function (which returns a boxed value) only turns null
             into an exception: the function can be called directly,
             with the local handler *)
          (not direct) && not (raising && boxed_params)
      | None -> false
    then return (W.Call (f, args))
    else if raising
    then
      match label_index_opt context exception_handler_pc with
      | Some label ->
          return (W.Br_on_null (label, W.Call (Option.value ~default:f wrapped, args)))
      | None -> (
          (* No handler for this call ([may_call_raising_function] did
             not expect one): use the wrapper. This only happens for
             wrapped functions called through a constant closure (see
             above). A function only called directly is always known at
             its call sites, so they get a handler. *)
          assert (not direct);
          match wrapped with
          | Some _ -> return (W.Call (f, args))
          | None -> assert false)
    else return (W.Call (Option.value ~default:f wrapped, args))

  let rec translate_expr ctx context x e =
    match e with
    | Apply { f; args; exact; _ } ->
        let cps = Var.Set.mem x ctx.in_cps in
        let* closure = load_and_box ctx f in
        if exact || List.length args = if cps then 2 else 1
        then
          let unique =
            (* The function statically known to be called, if any. With
               double translation, this is the appropriate version of a
               function with two versions (see [Global_flow.called_version]). *)
            match
              if exact
              then Global_flow.get_unique_closure ctx.global_flow_info ~call:x f
              else None
            with
            | Some (g, params, cont) when ctx.live.(Var.idx g) > 0 ->
                if not (Var.Map.mem g ctx.closures)
                then `Unknown
                else if cont
                then (
                  (* Double translation: CPS call to a function without
                     CPS version *)
                  assert (double_translation ());
                  `Direct_then_continue (g, params))
                else `Call (g, params)
            | Some _ | None -> `Unknown
          in
          let direct_call g params args =
            let* cl =
              (* Functions with constant closures ignore their environment. *)
              match closure with
              | GlobalGet global ->
                  let* init = get_global global in
                  if Option.is_some init then Value.unit else return closure
              | _ -> return closure
            in
            let* args =
              expression_list
                Fun.id
                (List.map2
                   ~f:(fun a p ->
                     convert
                       ~from:(Typing.var_type ctx.types a)
                       ~into:(Typing.var_type ctx.types p)
                       (load a))
                   args
                   params)
            in
            (* The environment argument is removed by
               [remove_env_arguments] if [g] does not take one *)
            let* e = known_call ctx context ~direct:true g args cl in
            return (g, e)
          in
          match unique with
          | `Call (g, params) ->
              let* g, e = direct_call g params args in
              convert
                ~from:(Typing.return_type ctx.types g)
                ~into:(Typing.var_type ctx.types x)
                (return e)
          | `Direct_then_continue (g, params) ->
              (* CPS call to a function without CPS version (double
                 translation): call its direct-style version and pass the
                 result to the continuation *)
              let n = List.length args - 1 in
              let k = List.nth args n in
              let* g, e =
                direct_call g params (List.filteri ~f:(fun i _ -> i < n) args)
              in
              Memory.call_continuation
                (load k)
                (* The result of the direct call is not bound to a variable:
                   [Lcm] cannot make this conversion explicit *)
                (convert
                   ~implicit:true
                   ~from:(Typing.return_type ctx.types g)
                   ~into:Top
                   (return e))
          | `Unknown -> (
              if cps && double_translation ()
              then
                Memory.cps_call_or_direct
                  ~arity:(List.length args)
                  f
                  (List.map ~f:(fun x -> load_and_box ctx x) args)
              else
                let funct = Var.fresh () in
                let* closure = tee funct (return closure) in
                let* ty, funct =
                  Memory.load_function_pointer ~cps ~arity:(List.length args) (load funct)
                in
                let* args = expression_list (fun x -> load_and_box ctx x) args in
                match funct with
                | W.RefFunc g ->
                    (* The code pointer of a constant closure can be known
                       without the flow analysis knowing the callee *)
                    known_call ctx context ~direct:false g args closure
                | _ -> return (W.Call_ref (ty, funct, args @ [ closure ])))
        else
          let* apply = need_apply_fun ~cps ~arity:(List.length args) in
          let* args = expression_list (fun x -> load_and_box ctx x) args in
          return (W.Call (apply, args @ [ closure ]))
    | Block (tag, a, _, _, _) ->
        if tag = 254
        then
          Memory.allocate_float_array
            (expression_list
               (fun x ->
                 convert ~from:(Typing.var_type ctx.types x) ~into:float_u (load x))
               (Array.to_list a))
        else
          Memory.allocate
            ~tag
            (expression_list (fun x -> load_and_box ctx x) (Array.to_list a))
    | Field (y, n, (Non_float | Immediate)) -> Memory.field (load_and_box ctx y) n
    | Field (y, n, Float) ->
        Memory.float_array_get
          (load_and_box ctx y)
          (return (W.Const (I32 (Int32.of_int n))))
        |> box_number_if_needed ctx x
    | Closure _ when Var.Set.mem x ctx.cps_sides ->
        (* Double translation: the CPS version of a function shares the
           closure of its direct-style version (see [cps_pairs]) *)
        Value.unit
    | Closure _ ->
        let cps_version = Var.Map.find_opt x ctx.cps_pairs in
        let* e =
          Closure.translate
            ~context:ctx.global_context
            ~closures:ctx.closures
            ~cps:(Var.Set.mem x ctx.in_cps)
            ?cps_version
            ~no_code_pointer:(Call_graph_analysis.direct_calls_only ctx.fun_info x)
            x
        in
        (match cps_version with
        | None -> ()
        | Some c ->
            (* Both versions have the same environment *)
            let info = Var.Map.find x ctx.closures in
            let info' = Var.Map.find c ctx.closures in
            assert (
              List.equal
                ~eq:Var.equal
                info.Closure_conversion.free_variables
                info'.Closure_conversion.free_variables);
            info'.id <- info.id);
        return e
    | Prim (Extern ("caml_cps_closure", _), [ Pv d; Pv _ ]) ->
        (* Double translation: the closure holds the code pointers of both
           versions (see [cps_pairs]) *)
        load d
    | Constant c ->
        Constant.translate
          ~unboxed:
            (match Typing.var_type ctx.types x with
            | Number (_, Unboxed) -> true
            | _ -> false)
          c
    | Special (Alias_prim _) -> assert false
    | Prim (Extern ("caml_alloc_dummy_function", _), [ _; Pc (Int arity) ]) ->
        (* Removed in OCaml 5.2 *)
        Closure.dummy ~cps:(effects_cps ()) ~arity:(Targetint.to_int_exn arity)
    | Prim (Extern ("caml_alloc_dummy_infix", _), _) ->
        Closure.dummy ~cps:(effects_cps ()) ~arity:1
    | Prim (Extern ("caml_get_global_data", _), []) ->
        let* x =
          let* typ = Value.block_type in
          register_import
            ~import_module:"env"
            ~name:"caml_global_data"
            (Global { mut = true; typ })
        in
        return (W.GlobalGet x)
    | Prim (Extern ("caml_get_global", _), [ Pc (String name) ]) ->
        let* x =
          let* context = get_context in
          match
            List.find_map
              ~f:(fun f ->
                match f with
                | W.Global { name = name'; exported_name = Some exported_name; _ }
                  when String.equal exported_name name -> Some name'
                | _ -> None)
              context.other_fields
          with
          | Some x -> return x
          | _ ->
              let* typ = Value.block_type in
              register_import ~import_module:"OCaml" ~name (Global { mut = true; typ })
        in
        return (W.GlobalGet x)
    | Prim (Extern ("caml_get_global_predef", _), [ Pc (String name) ]) ->
        let exported_name = "predef:" ^ name in
        let* x =
          let* context = get_context in
          match
            List.find_map
              ~f:(fun f ->
                match f with
                | W.Global { name = name'; exported_name = Some en; _ }
                  when String.equal en exported_name -> Some name'
                | _ -> None)
              context.other_fields
          with
          | Some x -> return x
          | _ ->
              let* typ = Value.block_type in
              register_import
                ~import_module:"OCaml"
                ~name:exported_name
                (Global { mut = true; typ })
        in
        return (W.GlobalGet x)
    | Prim (Extern ("caml_register_global", _), [ v; Pc (String name) ]) ->
        let v = transl_prim_arg ctx v in
        let x = Var.fresh_n name in
        let* () =
          let* typ = Value.block_type in
          let* dummy = Value.dummy_block in
          register_global x ~exported_name:name { mut = true; typ } dummy
        in
        seq
          (let* v = v in
           let* v_block = Value.as_block (return v) in
           let* () = instr (W.GlobalSet (x, v_block)) in
           let* f =
             register_import ~name:"caml_register_global" (Fun (Type.primitive_type 2))
           in
           let* name_str = Constant.translate ~unboxed:false (String name) in
           instr (W.Drop (W.Call (f, [ v; name_str ]))))
          Value.unit
    | Prim (Extern ("caml_register_global_predef", _), [ v; Pc (String name) ]) ->
        let exported_name = "predef:" ^ name in
        let v = transl_prim_arg ctx v in
        let x = Var.fresh_n name in
        let* () =
          let* typ = Value.block_type in
          let* dummy = Value.dummy_block in
          register_global x ~exported_name { mut = true; typ } dummy
        in
        seq
          (let* v = v in
           let* v_block = Value.as_block (return v) in
           let* () = instr (W.GlobalSet (x, v_block)) in
           let* f =
             register_import
               ~name:"caml_register_global_predef"
               (Fun (Type.primitive_type 2))
           in
           let* name_str = Constant.translate ~unboxed:false (String name) in
           instr (W.Drop (W.Call (f, [ v; name_str ]))))
          Value.unit
    | Prim (Not, [ x ]) -> (
        match get_type ctx x with
        | Int (Normalized | Unnormalized) -> Value.not (transl_prim_arg ctx ~typ:int_u x)
        | _ ->
            (* Zero is always an i31: no need to untag the value *)
            let* x = transl_prim_arg ctx ~typ:Top x in
            return (W.RefEq (x, W.RefI31 (Const (I32 0l)))))
    | Prim (Lt, [ x; y ]) -> translate_int_comparison ctx Arith.( < ) x y
    | Prim (Le, [ x; y ]) -> translate_int_comparison ctx Arith.( <= ) x y
    | Prim (Ult, [ x; y ]) -> translate_int_comparison ctx Arith.ult x y
    | Prim (Eq { int_only }, [ x; y ]) ->
        translate_int_equality ctx ~int_only ~negate:false x y
    | Prim (Neq { int_only }, [ x; y ]) ->
        translate_int_equality ctx ~int_only ~negate:true x y
    | Prim (Array_get _, [ x; y ]) ->
        Memory.array_get (transl_prim_arg ctx x) (transl_prim_arg ctx ~typ:int_n y)
    | Prim (Extern ("caml_array_unsafe_get", _), [ x; y ]) ->
        Memory.gen_array_get (transl_prim_arg ctx x) (transl_prim_arg ctx ~typ:int_n y)
    | Prim (p, l) -> (
        match p with
        | Extern (name, hint) when String.Hashtbl.mem internal_primitives name ->
            let _, args, _, _, f = String.Hashtbl.find internal_primitives name in
            let ctx =
              match args with
              | Typing.Any_representation -> { ctx with implicit_conversions = true }
              | Values | Typed _ | Computed _ -> ctx
            in
            f ctx context hint l |> box_number_if_needed ctx x
        | Extern (name, _) when String.Hashtbl.mem specialized_primitives name ->
            let ((_, arg_typ, _) as typ) =
              String.Hashtbl.find specialized_primitives name
            in
            let* f = register_import ~name (Fun (specialized_primitive_type typ)) in
            let rec loop acc arg_typ l =
              match arg_typ, l with
              | [], [] -> return (W.Call (f, List.rev acc))
              | repr :: rem, x :: r ->
                  let* x = transl_prim_arg ctx ?typ:(repr_type repr) x in
                  loop (x :: acc) rem r
              | [], _ :: _ | _ :: _, [] -> assert false
            in
            loop [] arg_typ l |> box_number_if_needed ctx x
        | Wasm_conversion c -> (
            match c, l with
            | _, [ Pv v ] -> conversion c (load v)
            | _ -> assert false)
        | _ -> (
            let l = List.map ~f:(fun x -> transl_prim_arg ctx x) l in
            match p, l with
            | Extern (name, _), l ->
                let* f =
                  register_import ~name (Fun (Type.primitive_type (List.length l)))
                in
                let rec loop acc l =
                  match l with
                  | [] -> return (W.Call (f, List.rev acc))
                  | x :: r ->
                      let* x = x in
                      loop (x :: acc) r
                in
                loop [] l
            | IsInt _, [ x ] -> Value.is_int x
            | Vectlength kind, [ x ] -> (
                match kind with
                | Generic -> Memory.gen_array_length x
                | Value -> Memory.array_length x
                | Float ->
                    (* We use a generic array for empty float arrays. *)
                    let y = Var.fresh () in
                    let* cond = Memory.check_is_float_array (tee y x) in
                    let* ift = Memory.float_array_length (load y) in
                    let* iff = Arith.const 0l in
                    return (W.IfExpr (I32, cond, ift, iff)))
            | ( ( Not
                | Lt
                | Le
                | Eq _
                | Neq _
                | Ult
                | Array_get _
                | IsInt _
                | Vectlength _
                | Wasm_conversion _ )
              , _ ) -> assert false))

  and translate_instr ctx context i =
    match i with
    | Assign (x, y) ->
        (* Like the assignment of a block parameter (see
           [parallel_renaming]): [x] may have been globalized *)
        let tx = Typing.var_type ctx.types x in
        store
          ~always:true
          ?typ:(unboxed_type tx)
          x
          (convert ~from:(Typing.var_type ctx.types y) ~into:tx (load y))
    | Let (x, _)
      when Option.is_some (folded_js_float_var ctx x)
           || Var.Hashtbl.mem ctx.js_result_targets x -> return ()
    | Let (r, Prim (Extern (name, _), l)) when Var.Hashtbl.mem ctx.js_results r ->
        let z, kind = Var.Hashtbl.find ctx.js_results r in
        let tz = Typing.var_type ctx.types z in
        store
          ?typ:(unboxed_type tz)
          z
          (convert
             ~from:
               (match kind with
               | `F64 -> Number (Float, Unboxed)
               | `I32 -> Int Normalized)
             ~into:tz
             ((String.Hashtbl.find js_primitives name)
                (* The arguments are translated according to their types *)
                { ctx with implicit_conversions = true }
                (kind :> [ `Value | `F64 | `I32 ])
                l))
    | Let (x, e) ->
        let idx = Var.idx x in
        if idx < Array.length ctx.live && ctx.live.(idx) = 0
        then drop (translate_expr ctx context x e)
        else
          store
            ?typ:(unboxed_type (Typing.var_type ctx.types x))
            x
            (translate_expr ctx context x e)
    | Set_field (x, n, (Non_float | Immediate), y) ->
        Memory.set_field (load_and_box ctx x) n (load_and_box ctx y)
    | Set_field (x, n, Float, y) ->
        Memory.float_array_set
          (load_and_box ctx x)
          (return (W.Const (I32 (Int32.of_int n))))
          (convert ~from:(Typing.var_type ctx.types y) ~into:float_u (load y))
    | Offset_ref (x, n) ->
        Memory.set_field
          (load_and_box ctx x)
          0
          (Conv.tag
             Arith.(
               Conv.untag (Memory.field (load_and_box ctx x) 0) + const (Int32.of_int n)))
    | Array_set (x, y, z) ->
        Memory.array_set
          (load_and_box ctx x)
          (convert ~from:(Typing.var_type ctx.types y) ~into:int_n (load y))
          (load_and_box ctx z)
    | Event loc -> event loc

  and translate_instrs ctx context l =
    match l with
    | [] -> return ()
    | i :: rem ->
        let* () = translate_instr ctx context i in
        translate_instrs ctx context rem

  let parallel_renaming ~ctx params args =
    let rec visit visited prev s m x l =
      if not (Var.Set.mem x visited)
      then
        let visited = Var.Set.add x visited in
        let y = Var.Map.find x m in
        if Code.Var.compare x y = 0
        then visited, None, l
        else
          let tx = Typing.var_type ctx.types x in
          let ty = Typing.var_type ctx.types y in
          if Var.Set.mem y prev
          then
            let t = Code.Var.fresh () in
            visited, Some (y, ty, t, tx), (x, tx, t, tx) :: l
          else if Var.Set.mem y s
          then
            let visited, aliases, l = visit visited (Var.Set.add x prev) s m y l in
            match aliases with
            | Some (a, ta, b, tb) when Code.Var.compare a x = 0 ->
                visited, None, (b, tb, a, ta) :: (x, tx, y, ty) :: l
            | _ -> visited, aliases, (x, tx, y, ty) :: l
          else visited, None, (x, tx, y, ty) :: l
      else visited, None, l
    in
    let visit_all params args =
      let m = Subst.build_mapping params args in
      let s = List.fold_left params ~init:Var.Set.empty ~f:(fun s x -> Var.Set.add x s) in
      let _, l =
        Var.Set.fold
          (fun x (visited, l) ->
            let visited, _, l = visit visited Var.Set.empty s m x l in
            visited, l)
          s
          (Var.Set.empty, [])
      in
      l
    in
    let l = visit_all params args in
    List.fold_left
      l
      ~f:(fun continuation (y, ty, x, tx) ->
        let* () = continuation in
        store ~always:true ?typ:(unboxed_type ty) y (convert ~from:tx ~into:ty (load x)))
      ~init:(return ())

  let extend_context fall_through context =
    match fall_through with
    | (`Block _ | `Catch | `Skip) as b -> b :: context
    | `Return -> `Skip :: context

  (* Walk the dominator subtree of [pc] (the structural region of the
     loop body, try body, or function body that the wrap covers),
     skipping any nested try body since it carries its own wrap. *)
  let needed_handlers ctx (p : program) ~dom pc =
    let fold : 'c. _ -> _ -> (Addr.t -> 'c -> 'c) -> 'c -> 'c =
     fun _blocks pc' f accu ->
      let block = Addr.Map.find pc' p.blocks in
      let try_body =
        match block.branch with
        | Pushtrap ((pc'', _), _, _) -> Some pc''
        | _ -> None
      in
      Addr.Set.fold
        (fun child acc ->
          match try_body with
          | Some pc'' when pc'' = child -> acc
          | _ -> f child acc)
        (Structure.get_edges dom pc')
        accu
    in
    Code.traverse
      { fold }
      (fun pc n ->
        let block = Addr.Map.find pc p.blocks in
        List.fold_left
          ~f:(fun n i ->
            match i with
            | Let
                ( _
                , Prim
                    ( Extern
                        ( ( "caml_ba_get_1"
                          | "caml_ba_get_2"
                          | "caml_ba_get_3"
                          | "caml_ba_set_1"
                          | "caml_ba_set_2"
                          | "caml_ba_set_3" )
                        , Some (Optimization_hint.Hint_bigarray { unsafe = true; _ }) )
                    , _ ) ) -> n
            | Let
                ( _
                , Prim
                    ( Extern
                        ( ( "caml_string_get"
                          | "caml_bytes_get"
                          | "caml_string_set"
                          | "caml_bytes_set"
                          | "caml_check_bound"
                          | "caml_check_bound_gen"
                          | "caml_check_bound_float"
                          | "caml_checked_int32_to_int"
                          | "caml_checked_nativeint_to_int"
                          | "caml_checked_int64_to_int"
                          | "caml_ba_get_1"
                          | "caml_ba_get_2"
                          | "caml_ba_get_3"
                          | "caml_ba_float32_get_1"
                          | "caml_ba_float32_get_2"
                          | "caml_ba_float32_get_3"
                          | "caml_ba_get_generic"
                          | "caml_ba_set_1"
                          | "caml_ba_set_2"
                          | "caml_ba_set_3"
                          | "caml_ba_set_generic"
                          | "caml_ba_float32_set_1"
                          | "caml_ba_float32_set_2"
                          | "caml_ba_float32_set_3" )
                        , _ )
                    , _ ) ) ->
                let zero_divide, _, exn = n in
                zero_divide, true, exn
            | Let
                ( _
                , Prim
                    ( Extern
                        ( ( "%int_div"
                          | "%int_mod"
                          | "caml_int32_div"
                          | "caml_int32_mod"
                          | "caml_int64_div"
                          | "caml_int64_mod"
                          | "caml_nativeint_div"
                          | "caml_nativeint_mod" )
                        , _ )
                    , _ ) ) ->
                let _, bound_error, exn = n in
                true, bound_error, exn
            | Let (_, Apply { f; exact; _ }) when may_call_raising_function ctx f exact ->
                let zero_divide, bound_error, _ = n in
                zero_divide, bound_error, true
            | _ -> n)
          ~init:n
          block.body)
      pc
      p.blocks
      (false, false, false)

  let wrap_with_handler needed pc handler ~result_typ ~fall_through ~context body =
    if needed
    then
      let* () =
        block
          { params = []; result = [] }
          (body ~result_typ:[] ~fall_through:(`Block pc) ~context:(`Block pc :: context))
      in
      if List.is_empty result_typ
      then handler
      else
        let* () = handler in
        instr W.Unreachable
    else body ~result_typ ~fall_through ~context

  let wrap_with_handlers ~location ctx p ~dom pc ~result_typ ~fall_through ~context body =
    let need_zero_divide_handler, need_bound_error_handler, need_exception_handler =
      needed_handlers ctx p ~dom pc
    in
    wrap_with_handler
      need_exception_handler
      exception_handler_pc
      (match location with
      | `Toplevel ->
          let* exn = take_exception in
          let* tag = register_import ~name:exception_name (Tag Type.value) in
          instr (Throw (tag, exn))
      | `Exception_handler -> (
          match catch_index context with
          | Some i ->
              let* exn = take_exception in
              instr (Br (i, Some exn))
          | None -> assert false)
      | `Function -> instr (Return (Some (RefNull Eq))))
      (wrap_with_handler
         need_bound_error_handler
         bound_error_pc
         (let* f =
            register_import ~name:"caml_bound_error" (Fun { params = []; result = [] })
          in
          instr (CallInstr (f, [])))
         (wrap_with_handler
            need_zero_divide_handler
            zero_divide_pc
            (let* f =
               register_import
                 ~name:"caml_raise_zero_divide"
                 (Fun { params = []; result = [] })
             in
             instr (CallInstr (f, [])))
            body))
      ~result_typ
      ~fall_through
      ~context

  (* A function with the generic calling convention, which calls the
     function [body_name], whose parameters have the types given by
     [params] (followed by the environment), with whether they are
     used, and whose return value has type [return_type]. The wrapper
     converts its arguments, and the return value. With [raising], the
     function returns null instead of raising an exception, which the
     wrapper throws. *)
  let wrapper_function ~context ~name ~body_name ~params ~return_type ~raising =
    let params = params @ [ Typing.Top, true ] in
    let param_names = List.map ~f:(fun _ -> Var.fresh ()) params in
    let locals, body =
      function_body
        ~context
        ~return_exn:false
        ~param_names
        ~body:
          (let* () = no_event in
           let* () =
             List.fold_left
               ~f:(fun l x ->
                 let* () = l in
                 let* _ = add_var x in
                 return ())
               ~init:(return ())
               param_names
           in
           let* args =
             expression_list
               (fun (x, (typ, used)) ->
                 if used || not (Typing.is_unboxed typ)
                 then convert ~implicit:true ~from:Top ~into:typ (load x)
                 else
                   (* The argument can be the dead code sentinel, an
                      integer, when the parameter is not used: pass a
                      dummy value rather than converting it *)
                   convert
                     ~implicit:true
                     ~from:(Int Normalized)
                     ~into:typ
                     (return (W.Const (I32 0l))))
               (List.combine param_names params)
           in
           if raising
           then
             let* () =
               block
                 { params = []; result = [] }
                 (instr (Return (Some (Br_on_null (0, Call (body_name, args))))))
             in
             let* exn = take_exception in
             let* tag = register_import ~name:exception_name (Tag Type.value) in
             instr (Throw (tag, exn))
           else
             let* res =
               convert
                 ~implicit:true
                 ~from:return_type
                 ~into:Top
                 (return (W.Call (body_name, args)))
             in
             instr (Return (Some res)))
    in
    (* The function is post-processed in [f] below. *)
    W.Function
      { name
      ; exported_name = None
      ; typ = None
      ; signature = Type.func_type (List.length params - 1)
      ; param_names
      ; locals
      ; body
      }

  let translate_function
      p
      ctx
      name_opt
      ~toplevel_name
      ~unit_name
      params
      ((pc, _) as cont)
      cloc
      acc =
    if count_conversion_sites ()
    then
      current_function :=
        Printf.sprintf
          "%s%s%s"
          (* Separately compiled units number their sites independently *)
          (match unit_name with
          | Some u -> u ^ "."
          | None -> "")
          (match name_opt with
          | Some f -> Format.asprintf "%a" Var.print f
          | None -> "toplevel")
          (match cloc with
          | Some { Parse_info.src = Some src; line; _ } ->
              Printf.sprintf " (%s:%d)" src line
          | Some _ | None -> "");
    let return_type =
      match name_opt with
      | Some f -> Typing.return_type ctx.types f
      | _ -> Typing.Top
    in
    let return_exn =
      match name_opt with
      | Some f -> Var.Hashtbl.mem ctx.raising_funcs f
      | _ -> false
    in
    let g = Structure.build_graph ctx.blocks pc in
    let dom = Structure.dominator_tree g in
    let rec translate_tree result_typ fall_through pc context =
      let block = Addr.Map.find pc ctx.blocks in
      let keep_ouside pc' =
        match block.branch with
        | Switch _ -> true
        | Cond (_, (pc1, _), (pc2, _)) when pc' = pc1 && pc' = pc2 -> true
        | _ -> Structure.is_merge_node g pc'
      in
      let code ~context =
        let block = Addr.Map.find pc ctx.blocks in
        let* () = translate_instrs ctx context block.body in
        translate_node_within
          ~result_typ
          ~fall_through
          ~pc
          ~l:
            (pc
            |> Structure.get_edges dom
            |> Addr.Set.elements
            |> List.filter ~f:keep_ouside
            |> Structure.sort_in_post_order g)
          ~context
      in
      if Structure.is_loop_header g pc
      then
        loop { params = []; result = result_typ } (code ~context:(`Block pc :: context))
      else code ~context
    and translate_node_within ~result_typ ~fall_through ~pc ~l ~context =
      match l with
      | pc' :: rem ->
          let* () =
            let code ~context =
              translate_node_within
                ~result_typ:[]
                ~fall_through:(`Block pc')
                ~pc
                ~l:rem
                ~context
            in
            (* Do not insert a block if the inner code contains a
               structured control flow instruction ([if] or [try] *)
            if
              (not (List.is_empty rem))
              ||
              let block = Addr.Map.find pc ctx.blocks in
              match block.branch with
              | Cond _ | Pushtrap _ -> false (*ZZZ also some Switch*)
              | _ -> true
            then
              block { params = []; result = [] } (code ~context:(`Block pc' :: context))
            else code ~context
          in
          translate_tree result_typ fall_through pc' context
      | [] -> (
          let block = Addr.Map.find pc ctx.blocks in
          let branch = block.branch in
          match branch with
          | Branch cont -> translate_branch result_typ fall_through pc cont context
          | Return x -> (
              let* e =
                convert ~from:(Typing.var_type ctx.types x) ~into:return_type (load x)
              in
              match fall_through with
              | `Return -> instr (Push e)
              | `Block _ | `Catch | `Skip -> instr (Return (Some e)))
          | Cond (x, cont1, cont2) ->
              let context' = extend_context fall_through context in
              if_
                { params = []; result = result_typ }
                (match Typing.var_type ctx.types x with
                | Int Normalized -> load x
                | Int Unnormalized -> Conv.shift (load x)
                | _ ->
                    (* The tested value is a number only on a dead path *)
                    Value.check_is_not_zero (load_and_box ctx x))
                (translate_branch result_typ fall_through pc cont1 context')
                (translate_branch result_typ fall_through pc cont2 context')
          | Stop -> (
              let* e = Value.unit in
              match fall_through with
              | `Return -> instr (Push e)
              | `Block _ | `Catch | `Skip -> instr (Return (Some e)))
          | Switch (x, a) ->
              let len = Array.length a in
              let l = Array.to_list (Array.sub a ~pos:0 ~len:(len - 1)) in
              let dest (pc, args) =
                assert (List.is_empty args);
                label_index context pc
              in
              let* e = convert ~from:(Typing.var_type ctx.types x) ~into:int_n (load x) in
              instr (Br_table (e, List.map ~f:dest l, dest a.(len - 1)))
          | Raise (x, _) -> (
              (* The exception is a value. It is an integer or an unboxed
                 number only on a dead path. *)
              let* e = load_and_box ctx x in
              match fall_through with
              | `Catch -> instr (Push e)
              | `Block _ | `Return | `Skip -> (
                  match catch_index context with
                  | Some i -> instr (Br (i, Some e))
                  | None ->
                      if return_exn
                      then
                        let* exn = caml_exception_global in
                        let* () = instr (GlobalSet (exn, e)) in
                        instr (Return (Some (RefNull Eq)))
                      else
                        let* tag =
                          register_import ~name:exception_name (Tag Type.value)
                        in
                        instr (Throw (tag, e))))
          | Pushtrap (cont, x, cont') ->
              handle_exceptions
                ~result_typ
                ~fall_through
                ~context:(extend_context fall_through context)
                (wrap_with_handlers
                   ~location:`Exception_handler
                   ctx
                   p
                   ~dom
                   (fst cont)
                   (fun ~result_typ ~fall_through ~context ->
                     translate_branch result_typ fall_through pc cont context))
                x
                (fun ~result_typ ~fall_through ~context ->
                  translate_branch result_typ fall_through pc cont' context)
          | Poptrap cont -> translate_branch result_typ fall_through pc cont context)
    and translate_branch result_typ fall_through src (dst, args) context =
      let* () =
        if List.is_empty args
        then return ()
        else
          let block = Addr.Map.find dst ctx.blocks in
          parallel_renaming ~ctx block.params args
      in
      match fall_through with
      | `Block dst' when dst = dst' -> return ()
      | _ ->
          if
            (src >= 0 && Structure.is_backward g src dst) || Structure.is_merge_node g dst
          then instr (Br (label_index context dst, None))
          else translate_tree result_typ fall_through dst context
    in
    let bind_parameters =
      List.fold_left
        ~f:(fun l x ->
          let* _ = l in
          let* _ = add_var ?typ:(unboxed_type (Typing.var_type ctx.types x)) x in
          return ())
        ~init:(return ())
        params
    in
    let build_initial_env =
      let* () = bind_parameters in
      match name_opt with
      | Some f ->
          let pair = Var.Map.mem f ctx.cps_pairs in
          let* () =
            Closure.bind_environment
              ~context:ctx.global_context
              ~closures:ctx.closures
              ~cps:(Var.Set.mem f ctx.in_cps)
              ~pair
              ~no_code_pointer:(Call_graph_analysis.direct_calls_only ctx.fun_info f)
              f
          in
          (* Double translation: the code refers to a function with two
             versions through the variable bound by [caml_cps_closure]
             (see [pair_of]), which is not part of the environment.
             Bind it to the shared closure, for the current function and
             for the other members of its recursive group. *)
          let info = Var.Map.find f ctx.closures in
          List.fold_left
            ~f:(fun acc (g, _) ->
              let* () = acc in
              match Var.Map.find_opt g ctx.public_name with
              | None -> return ()
              | Some x ->
                  let d, _ = Var.Map.find x ctx.pair_of in
                  define_var
                    x
                    (let* c = get_constant d in
                     match c with
                     | Some e -> return e
                     | None -> load g))
            ~init:(return ())
            info.Closure_conversion.functions
      | None -> return ()
    in
    (*
  Format.eprintf "=== %d ===@." pc;
*)
    let without_env =
      match name_opt with
      | None -> false
      | Some f -> Var.Hashtbl.mem ctx.global_context.functions_without_env f
    in
    let param_names =
      match name_opt with
      | None -> []
      | Some f -> if without_env then params else params @ [ f ]
    in
    let param_count = List.length param_names in
    (match name_opt with
    | None -> ctx.global_context.globalized_variables <- Globalize.f p g ctx.closures
    | Some _ -> ());
    let locals, body =
      function_body
        ~context:ctx.global_context
        ~return_exn
        ~param_names
        ~body:
          (let* () =
             let block = Addr.Map.find pc ctx.blocks in
             match block.body with
             | Event start_loc :: _ -> event start_loc
             | _ -> no_event
           in
           let* () = build_initial_env in
           let* () =
             wrap_with_handlers
               ~location:(if return_exn then `Function else `Toplevel)
               ctx
               p
               ~dom
               pc
               ~result_typ:[ Option.value ~default:Type.value (unboxed_type return_type) ]
               ~fall_through:`Return
               ~context:[]
               (fun ~result_typ ~fall_through ~context ->
                 translate_branch result_typ fall_through (-1) cont context)
           in
           match cloc with
           | Some loc -> event loc
           | None -> return ())
    in
    let wrapped =
      match name_opt with
      | Some f ->
          Option.map ~f:(fun w -> w.body) (Var.Hashtbl.find_opt ctx.wrapped_funcs f)
      | None -> None
    in
    let signature =
      match name_opt with
      | None -> Type.primitive_type param_count
      | Some f ->
          if
            Call_graph_analysis.direct_calls_only ctx.fun_info f || Option.is_some wrapped
          then
            { W.params =
                (List.map
                   ~f:(fun x ->
                     Option.value
                       ~default:Type.value
                       (unboxed_type (Typing.var_type ctx.types x)))
                   params
                @ if without_env then [] else [ Type.value ])
            ; result =
                [ Option.value
                    ~default:(if return_exn then Type.value_or_exn else Type.value)
                    (unboxed_type return_type)
                ]
            }
          else Type.func_type (param_count - 1)
    in
    (* The function is post-processed in [f] below. *)
    let acc =
      match name_opt, wrapped with
      | Some f, Some body_name ->
          wrapper_function
            ~context:ctx.global_context
            ~name:f
            ~body_name
            ~params:
              (List.map
                 ~f:(fun x -> Typing.var_type ctx.types x, ctx.live.(Var.idx x) > 0)
                 params)
            ~return_type
            ~raising:return_exn
          :: acc
      | _ -> acc
    in
    W.Function
      { name =
          (match name_opt, wrapped with
          | None, _ -> toplevel_name
          | Some _, Some body_name -> body_name
          | Some x, None -> x)
      ; exported_name =
          (match name_opt with
          | None -> Option.map ~f:(fun name -> name ^ ".init") unit_name
          | Some _ -> None)
      ; typ = None
      ; signature
      ; param_names
      ; locals
      ; body
      }
    :: acc

  (* Remove the environment argument of the direct calls to the
     functions which do not take one. Whether a function takes an
     environment is decided when its closure is translated, which can
     happen after a call to it is translated. The environment argument
     is the last one, and is either a variable or a constant: dropping
     it has no effect. *)
  let remove_env_arguments ~functions_without_env body =
    let args f l =
      if Var.Hashtbl.mem functions_without_env f
      then List.rev (List.tl (List.rev l))
      else l
    in
    let rec expression e =
      match Wasm_traverse.map_expression ~expression ~instructions e with
      | W.Call (f, l) -> W.Call (f, args f l)
      | e -> e
    and instructions l = List.map ~f:instruction l
    and instruction i =
      match Wasm_traverse.map_instruction ~expression ~instructions i with
      | W.CallInstr (f, l) -> W.CallInstr (f, args f l)
      | Return_call (f, l) -> Return_call (f, args f l)
      | i -> i
    in
    instructions body

  let init_function ~context ~fs_init ~to_link =
    let name = Code.Var.fresh_n "initialize" in
    let signature = { W.params = []; result = [ Type.value ] } in
    let locals, body =
      function_body
        ~context
        ~return_exn:false
        ~param_names:[]
        ~body:
          (let* () =
             (* Set up the pseudo filesystem before running the program *)
             List.fold_left
               ~f:(fun prev (name, args) ->
                 let* () = prev in
                 let* f =
                   register_import
                     ~import_module:"env"
                     ~name
                     (Fun (Type.primitive_type (List.length args)))
                 in
                 let* args =
                   expression_list
                     (fun s -> Constant.translate ~unboxed:false (String s))
                     args
                 in
                 instr (Drop (Call (f, args))))
               ~init:(return ())
               fs_init
           in
           List.fold_right
             ~f:(fun name cont ->
               let* f =
                 register_import
                   ~import_module:"OCaml"
                   ~name:(name ^ ".init")
                   (Fun signature)
               in
               let* () = instr (Drop (Call (f, []))) in
               cont)
             ~init:(instr (Push (RefI31 (Const (I32 0l)))))
             to_link)
    in
    (* Set the globals holding the long strings *)
    let body = List.rev_append context.init_code body in
    context.init_code <- [];
    context.other_fields <-
      W.Function
        { name
        ; exported_name = None
        ; typ = None
        ; signature
        ; param_names = []
        ; locals
        ; body
        }
      :: context.other_fields;
    name

  let add_missing_primitives ~context l =
    let failwith_desc = W.Fun { params = [ Type.value ]; result = [] } in
    List.iter l ~f:(fun (exported_name, arity) ->
        let name = Code.Var.fresh_n exported_name in
        let locals, body =
          function_body
            ~context
            ~return_exn:false
            ~param_names:[]
            ~body:
              (let* failwith =
                 register_import ~import_module:"env" ~name:"caml_failwith" failwith_desc
               in
               let* msg =
                 Constant.translate
                   ~unboxed:false
                   (String (exported_name ^ " not implemented"))
               in
               let* () = instr (CallInstr (failwith, [ msg ])) in
               push Value.unit)
        in
        context.other_fields <-
          W.Function
            { name
            ; exported_name = Some exported_name
            ; typ = None
            ; signature = Type.primitive_type arity
            ; param_names = []
            ; locals
            ; body
            }
          :: context.other_fields)

  let entry_point context toplevel_fun entry_name =
    let signature, param_names, body = entry_point ~toplevel_fun in
    let locals, body = function_body ~context ~return_exn:false ~param_names ~body in
    W.Function
      { name = Var.fresh_n "entry_point"
      ; exported_name = Some entry_name
      ; typ = None
      ; signature
      ; param_names
      ; locals
      ; body
      }

  module Curry = Curry.Make (Target)

  let add_start_function ~context toplevel_name =
    context.other_fields <-
      entry_point context toplevel_name "_initialize" :: context.other_fields

  let add_init_function ~context ~fs_init ~to_link =
    add_start_function ~context (init_function ~context ~fs_init ~to_link)

  let f
      ~profile
      ~context:global_context
      ~unit_name
      (p : Code.program)
      ~live_vars
      ~in_cps (*
    ~should_export
*)
      ~global_flow_info
      ~fun_info
      ~types
      ~raising_funcs
      ~wrapped_funcs =
    global_context.unit_name <- unit_name;
    global_context.wasm_opt <- Binaryen.optimizes profile;
    let p, closures = Closure_conversion.f p in
    let js_float_args, js_results, js_result_targets = js_conversions p closures in
    (*
  Code.Print.program (fun _ _ -> "") p;
*)
    let cps_pairs, cps_sides, pair_of, public_name =
      Var.Hashtbl.fold
        (fun x (d, c) (cps_pairs, cps_sides, pair_of, public_name) ->
          ( Var.Map.add d c cps_pairs
          , Var.Set.add c cps_sides
          , Var.Map.add x (d, c) pair_of
          , Var.Map.add d x (Var.Map.add c x public_name) ))
        global_flow_info.Global_flow.info_cps_closures
        (Var.Map.empty, Var.Set.empty, Var.Map.empty, Var.Map.empty)
    in
    let ctx =
      { live = live_vars
      ; in_cps
      ; global_flow_info
      ; fun_info
      ; types
      ; js_float_args
      ; js_results
      ; js_result_targets
      ; raising_funcs
      ; wrapped_funcs
      ; blocks = p.blocks
      ; closures
      ; global_context
      ; cps_pairs
      ; cps_sides
      ; pair_of
      ; public_name
      ; implicit_conversions = false
      }
    in
    let toplevel_name = Var.fresh_n "toplevel" in
    let functions =
      Code.fold_closures_outermost_first
        p
        (fun name_opt params cont cloc ->
          translate_function p ctx name_opt ~toplevel_name ~unit_name params cont cloc)
        []
    in
    let functions =
      List.concat_map
        ~f:(fun f ->
          match f with
          | W.Function ({ name; locals; body; _ } as f)
            when Code.Var.equal name toplevel_name ->
              (* [init_code] is stored in reverse execution order: reverse it
                 so that initialization code runs in registration order. In
                 particular, code patching interned strings into other
                 constants must run after the globals holding these strings
                 have been set. *)
              let body = List.rev global_context.init_code @ body in
              if Config.Flag.split_toplevel ()
              then
                let locals, body, pieces = Split_toplevel.f ~name ~locals body in
                W.Function { f with locals; body } :: pieces
              else [ W.Function { f with body } ]
          | _ -> [ f ])
        functions
    in
    (* The functions are post-processed once they have all been
       generated, so that this can rely on information about the whole
       module, and after the toplevel function has been split, so that
       we do not initialize locals which are moved to the outlined
       functions. The direct calls are fixed before, since the
       post-processing could move code into the environment arguments. *)
    let functions =
      List.map
        ~f:(fun f ->
          match f with
          | W.Function ({ param_names; signature; locals; body; _ } as f) ->
              let body =
                if Var.Hashtbl.length global_context.functions_without_env = 0
                then body
                else
                  remove_env_arguments
                    ~functions_without_env:global_context.functions_without_env
                    body
              in
              let locals, body =
                post_process_function_body
                  ~profile
                  ~param_names
                  ~param_types:signature.params
                  ~locals
                  body
              in
              W.Function { f with locals; body }
          | _ -> f)
        functions
    in
    global_context.init_code <- [];
    global_context.other_fields <- List.rev_append functions global_context.other_fields;
    let js_code = StringMap.bindings global_context.fragments in
    global_context.fragments <- StringMap.empty;
    Curry.f ~profile ~context:global_context;
    toplevel_name, js_code

  let output ~context =
    let imports =
      List.concat
        (List.map
           ~f:(fun (import_module, m) ->
             List.concat_map
               ~f:(fun (import_name, l) ->
                 List.rev_map
                   ~f:(fun (name, desc) ->
                     W.Import { import_module; import_name; name; desc })
                   l)
               (StringMap.bindings m))
           (StringMap.bindings context.imports))
    in
    let constant_data =
      List.map
        ~f:(fun (name, contents) -> W.Data { name; contents })
        (Var.Map.bindings context.data_segments)
    in
    Inline_globals.f (List.rev_append context.other_fields (imports @ constant_data))

  let init () =
    Typing.reset ();
    Primitive.register "caml_make_array" `Mutable None None;
    Primitive.register "caml_array_of_uniform_array" `Mutable None None;
    Primitive.register "caml_array_unsafe_get" `Mutable None None;
    Primitive.register "caml_alloc_dummy" `Pure None None;
    Primitive.register "caml_alloc_dummy_float" `Pure None None;
    Primitive.register "caml_alloc_dummy_mixed" `Pure None None;
    Primitive.register "caml_js_to_int32" `Pure None None;
    Primitive.register "caml_js_to_nativeint" `Pure None None;
    Primitive.register "caml_js_from_bool" `Pure None None;
    Primitive.register "caml_js_to_bool" `Pure None None;
    Primitive.register "caml_js_equals" `Mutable None None;
    Primitive.register "caml_js_strict_equals" `Mutable None None;
    (* These primitives are rewritten by [Specialize_js] before code
       generation, but need to be registered so that
       [Primitive.get_external] reports them as available for the
       toplevel. *)
    Primitive.register "caml_array_get_addr" `Mutable None None;
    Primitive.register "caml_array_set_addr" `Mutable None None;
    String.Hashtbl.iter
      (fun name (k, args, unbox, typ, _) ->
        Primitive.register name k None None;
        Typing.register_prim name ~args ~kind:k ~unbox typ)
      internal_primitives;
    String.Hashtbl.iter
      (fun name (k, param_types, typ) ->
        Primitive.register name k None None;
        Typing.register_prim
          name
          ~kind:k
          ~args:
            (Typed
               (List.map
                  ~f:(fun ty -> Option.value ~default:Typing.Top (repr_type ty))
                  param_types))
          ~unbox:
            (List.exists
               ~f:(fun ty ->
                 match ty with
                 | Int32 | Nativeint | Int64 | Float | Float32 -> true
                 | Value | Int _ -> false)
               param_types)
          (Option.value ~default:Typing.Top (repr_type typ)))
      specialized_primitives;
    (* Runtime primitives returning an integer. They are called like other
       primitives: only their result type is declared, so that the type
       analysis does not lose track of integers flowing through them. *)
    List.iter
      ~f:(fun name ->
        if not (String.Hashtbl.mem internal_primitives name)
        then Typing.register_prim name ~unbox:false (Int Ref))
      [ "caml_int_of_string"
      ; "caml_string_compare"
      ; "caml_bytes_compare"
      ; "caml_string_equal"
      ; "caml_string_notequal"
      ; "caml_string_lessthan"
      ; "caml_bytes_equal"
      ; "caml_hash"
      ; "caml_obj_tag"
      ; "caml_ml_input_char"
      ; "caml_ml_input_int"
      ; "caml_ml_input"
      ; "caml_ml_channel_size"
      ; "caml_ml_pos_in"
      ; "caml_ml_pos_out"
      ; "caml_ba_dim"
      ; "caml_ba_num_dims"
      ; "caml_lex_engine"
      ; "caml_new_lex_engine"
      ]
end

(* Make sure we can use [br_table] for switches *)
let fix_switch_branches p =
  let p' = ref p in
  let updates = ref Addr.Map.empty in
  let fix_branches l =
    Array.iteri
      ~f:(fun i ((pc, args) as cont) ->
        if not (List.is_empty args)
        then
          l.(i) <-
            ( (let l = Addr.Map.find_opt pc !updates |> Option.value ~default:[] in
               match
                 List.find_map
                   ~f:(fun (args', pc') ->
                     if List.equal ~eq:Var.equal args' args then Some pc' else None)
                   l
               with
               | Some x -> x
               | None ->
                   let pc' = !p'.free_pc in
                   p' :=
                     { !p' with
                       blocks =
                         Addr.Map.add
                           pc'
                           { params = []; body = []; branch = Branch cont }
                           !p'.blocks
                     ; free_pc = pc' + 1
                     };
                   updates := Addr.Map.add pc ((args, pc') :: l) !updates;
                   pc')
            , [] ))
      l
  in
  Addr.Map.iter
    (fun _ block ->
      match block.branch with
      | Switch (_, l) -> fix_branches l
      | _ -> ())
    p.blocks;
  !p'

module G = Generate (Gc_target)

let init = G.init

let start () = make_context ~value_type:Gc_target.Type.value

let f
    ~profile
    ~context
    ~unit_name
    p
    ~live_vars
    ~in_cps
    ~deadcode_sentinel
    ~global_flow_data =
  let global_flow_state, global_flow_info = global_flow_data in
  let fun_info =
    Call_graph_analysis.f
      ~wrappable:(fun _ ->
        (* With CPS, functions are called through closures with a
           different calling convention. With double translation, the
           wrapper is the direct-style code of the closure, which can
           also have a CPS version. *)
        match Config.effects () with
        | `Disabled | `Jspi | `Native | `Double_translation -> true
        | `Cps -> false)
      p
      global_flow_info
  in
  (* The range analysis is too costly for [--opt 1], where the global flow
     analysis is less precise anyway *)
  let int_ranges =
    if
      Config.Flag.int_range ()
      &&
      match (profile : Profile.t) with
      | O1 -> false
      | O2 | O3 -> true
    then Some (Int_range.f ~global_flow_state ~global_flow_info p)
    else None
  in
  let types, raising_funcs =
    Typing.f
      ~global_flow_state
      ~global_flow_info
      ~fun_info
      ~deadcode_sentinel
      ~int_ranges
      ~raising_functions:(fun types ->
        (* Computed before the removal of bound checks below, which
           does not change the raising functions (only [Raise]
           branches and calls matter) *)
        Call_graph_analysis.raising_functions
          p
          global_flow_info
          fun_info
          ~tail_calls:true
          (fun f ->
            (* Integer return values get tagged (see [Typing.f]) *)
            match Typing.return_type types f with
            | Number (_, Unboxed) -> false
            | Int _ | Number (_, Boxed) | Top | Bot | Tuple _ | Bigarray _ | Null -> true))
      p
  in
  let p =
    match int_ranges with
    | Some ranges -> Bound_checks.f ~types ~ranges p
    | None -> p
  in
  let p, types, in_cps, global_flow_info =
    if Config.Flag.lcm ()
    then Lcm.f p types ~live_vars ~in_cps ~global_flow_info
    else p, types, in_cps, global_flow_info
  in
  (* Functions called through closures whose calling convention
     differs from the generic one get a wrapper *)
  let wrapped_funcs = Var.Hashtbl.create 16 in
  Code.fold_closures
    p
    (fun name_opt params _ _ () ->
      match name_opt with
      | Some f
        when (not (Call_graph_analysis.direct_calls_only fun_info f))
             && (Var.Hashtbl.mem raising_funcs f
                || Call_graph_analysis.wrappable fun_info f
                   && (Typing.is_unboxed (Typing.return_type types f)
                      || List.exists
                           ~f:(fun x -> Typing.is_unboxed (Typing.var_type types x))
                           params)) ->
          Var.Hashtbl.replace
            wrapped_funcs
            f
            { body = Var.fork f
            ; boxed_params =
                List.for_all
                  ~f:(fun x -> not (Typing.is_unboxed (Typing.var_type types x)))
                  params
            }
      | Some _ | None -> ())
    ();
  let t = Timer.make () in
  let p = Structure.norm p in
  let p = fix_switch_branches p in
  let res =
    G.f
      ~profile
      ~context
      ~unit_name
      ~live_vars
      ~in_cps
      ~global_flow_info
      ~fun_info
      ~types
      ~raising_funcs
      ~wrapped_funcs
      p
  in
  Local_sink.report_stats ();
  Cast_reuse.report_stats ();
  Var_coalescing.report_stats ();
  if times () then Format.eprintf "  code gen.: %a@." Timer.print t;
  res

let add_start_function = G.add_start_function

let add_init_function = G.add_init_function

let add_missing_primitives = G.add_missing_primitives

let output ch ~context =
  let t = Timer.make () in
  let fields = G.output ~context in
  if times () then Format.eprintf "    fields: %a@." Timer.print t;
  Wat_output.f ch fields;
  if times () then Format.eprintf "  output: %a@." Timer.print t

let wasm_output ch ~opt_source_map_file ~context =
  let t = Timer.make () in
  let fields = G.output ~context in
  if times () then Format.eprintf "    fields: %a@." Timer.print t;
  Wasm_output.f ch ~opt_source_map_file fields;
  if times () then Format.eprintf "  output: %a@." Timer.print t

let compile ~unit_name code =
  let profile = Profile.O1 in
  let Driver.{ program; variable_uses; in_cps; deadcode_sentinel; _ }, global_flow_data =
    Driver.optimize_for_wasm ~shapes:false ~profile code
  in
  let context = start () in
  let toplevel_name, fragments =
    f
      ~profile
      ~context
      ~unit_name
      ~live_vars:variable_uses
      ~in_cps
      ~deadcode_sentinel
      ~global_flow_data
      program
  in
  add_start_function ~context toplevel_name;
  let fields = G.output ~context in
  let wasm_binary = Wasm_output.to_string fields in
  wasm_binary, fragments

let from_string ~prims ~debug ~unit_name s =
  let code = Parse_bytecode.from_string ~prims ~debug s in
  compile ~unit_name code
