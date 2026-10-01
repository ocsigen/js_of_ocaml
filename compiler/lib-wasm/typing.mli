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

module Integer : sig
  type kind =
    | Ref
    | Normalized
    | Unnormalized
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

type typ =
  | Top
  | Int of Integer.kind
  | Number of boxed_number * boxed_status
  | Tuple of typ array
  | Bigarray of Optimization_hint.Bigarray.t
  | Null
  | Bot

val constant_type : Code.constant -> typ

val join : typ -> typ -> typ

val conversion : from:typ -> into:typ -> Code.wasm_conversion option
(** The wasm conversion needed to coerce a value of type [from] into
    representation [into], or [None] if no conversion is needed or
    possible ([kind_mismatch]).
    Single source of truth for the box/unbox/tag/untag lattice. *)

val kind_mismatch : from:typ -> into:typ -> bool
(** Whether a number of another kind is expected (an untagged integer or an
    unboxed number of another kind), which happens on dead paths only. No
    conversion applies: the code generator uses a dummy value. *)

val conversion_type : Code.wasm_conversion -> typ
(** The type of the result of a conversion *)

val bigarray_element_type : Optimization_hint.Bigarray.kind -> typ

type t

val var_type : t -> Code.Var.t -> typ

val prim_result_type : t -> string -> Code.prim_arg list -> typ
(** The type of the result of a primitive, given the types of its
    arguments. It is [Top] for the primitives whose result type depends on
    the context of the call. *)

val set_var_type : t -> Code.Var.t -> typ -> unit

val return_type : t -> Code.Var.t -> typ

val is_unboxed : typ -> bool
(** Whether values of this type are not represented by references *)

val reset : unit -> unit

(** The arguments of a primitive *)
type prim_args =
  | Values  (** It takes values *)
  | Typed of typ list  (** It takes arguments of these types *)
  | Computed of
      (   hint:Optimization_hint.ccall option
       -> info:Global_flow.info
       -> (Code.prim_arg * typ) list
       -> typ list)
      (** It takes arguments of the types computed from its hint and from
          its arguments and their types *)
  | Any_representation
      (** It takes unboxed numbers boxed, and its other arguments in any
          representation, examining their types *)

val register_prim :
  string -> ?args:prim_args -> ?kind:Primitive.kind -> unbox:bool -> typ -> unit
(** The arguments are [Values] by default. The primitives which may raise an
    exception have kind [`Mutator] (the default). *)

val may_raise : Code.instr -> bool
(** Whether the execution of an instruction may not proceed to the next one:
    it is a call, or a primitive which may raise an exception *)

val prim_sig : string -> prim_args * typ

val f :
     global_flow_state:Global_flow.state
  -> global_flow_info:Global_flow.info
  -> fun_info:Call_graph_analysis.t
  -> deadcode_sentinel:Code.Var.t
  -> int_ranges:Int_range.t option
  -> raising_functions:(t -> unit Code.Var.Hashtbl.t)
  -> Code.program
  -> t * unit Code.Var.Hashtbl.t
(** The result of the range analysis, when available, is used to find the
    arithmetic operations which cannot overflow. Also returns the raising
    functions, computed by [raising_functions] from the types. Their integer
    return values are tagged, so that they can return null. *)
