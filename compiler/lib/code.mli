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

module Addr : sig
  type t = int

  val to_string : t -> string

  val zero : t

  val succ : t -> t

  val pred : t -> t

  module Set = Int_set
  module Map = Int_trie

  module Hashtbl : Hashtbl.S with type key = t
end

module Var : sig
  type t [@@ocaml.immediate]

  val print : Format.formatter -> t -> unit

  val equal : t -> t -> bool

  val idx : t -> int

  val of_idx : int -> t

  val fresh : unit -> t

  val fresh_n : string -> t

  val fork : t -> t

  val count : unit -> int

  val compare : t -> t -> int

  val get_name : t -> string option

  val set_name : t -> ?generated:bool -> string -> unit

  val generated_name : t -> bool

  val propagate_name : t -> t -> unit

  val forget_generated_name : t -> unit

  val reset : unit -> unit

  module Set : Int_set.S with type elt = t

  module Map : Map.S with type key = t

  module Hashtbl : Hashtbl.S with type key = t

  module Tbl : sig
    type key = t

    type 'a t

    type size = unit

    val get : 'a t -> key -> 'a

    val set : 'a t -> key -> 'a -> unit

    val length : 'a t -> int

    val make : size -> 'a -> 'a t

    val iter : (key -> 'a -> unit) -> 'a t -> unit
  end

  module ISet : sig
    type elt = t

    type t

    val empty : unit -> t

    val iter : (elt -> unit) -> t -> unit

    val mem : t -> elt -> bool

    val add : t -> elt -> unit

    val remove : t -> elt -> unit

    val copy : t -> t
  end
end

type cont = Addr.t * Var.t list

type field_type =
  | Non_float
  | Immediate  (** A field known to contain an immediate value *)
  | Float

type wasm_conversion =
  | Unbox_i32
  | Unbox_i64
  | Unbox_nativeint
  | Unbox_f64
  | Unbox_f32
  | Box_i32
  | Box_i64
  | Box_nativeint
  | Box_f64
  | Box_f32
  | Untag_int
  | Normalize_int
  | Tag_int

type prim =
  | Vectlength of Optimization_hint.array_kind
  | Array_get of field_type  (** [Non_float] or [Immediate], never [Float] *)
  | Extern of string * Optimization_hint.ccall option
  | Not
  | IsInt of { variant_only : bool }
      (** [variant_only]: the argument is a value of a variant type, whose
          immediates are constant constructors *)
  | Eq of { int_only : bool }
      (** [int_only]: both arguments are integers (an integer equality test
          rather than a physical comparison) *)
  | Neq of { int_only : bool }
  | Lt
  | Le
  | Ult
  | Wasm_conversion of wasm_conversion

type array_or_not =
  | Array
  | NotArray
  | Unknown

(** Introspection metadata attached to a block: the reserved header bits
    Introcaml associates to the block's descriptor (see [Introspect.Desc]). *)
module Block_desc : sig
  type t

  val none : t
  (** The block has no descriptor. *)

  val is_none : t -> bool

  val of_int : int -> t
  (** From the reserved header bits, [0] meaning {!none}. *)

  val to_int : t -> int

  val equal : t -> t -> bool

  val print : Format.formatter -> t -> unit
end

module Native_string : sig
  type t = private
    | Byte of string
    | Utf of Utf8_string.t

  val of_string : string -> t

  val of_bytestring : string -> t

  val equal : t -> t -> bool
end

type constant =
  | String of string
  | NativeString of Native_string.t
  | Float of Int64.t
  | Float32 of Int64.t
  | Float_array of Int64.t array * Block_desc.t
  | Int of Targetint.t
  | Int32 of Int32.t  (** Only produced when compiling to WebAssembly. *)
  | Int64 of Int64.t
  | NativeInt of Int32.t  (** Only produced when compiling to WebAssembly. *)
  | Tuple of int * constant array * array_or_not * Block_desc.t
  | Null_

module Constant : sig
  type t = constant

  val equal : t -> t -> bool
  (** Structural equality; floats are compared bitwise *)

  val ocaml_equal : t -> t -> bool option
  (** Guaranteed equality in terms of OCaml [(=)]: if [constant_equal a b =
    Some v], then [Poly.equal a b = v]. This is used for optimization purposes. *)
end

type loc =
  | No
  | Before of Addr.t
  | After of Addr.t

val noloc : loc

val location_of_pc : int -> loc

type prim_arg =
  | Pv of Var.t
  | Pc of constant

type special = Alias_prim of string

type mutability =
  | Immutable
  | Maybe_mutable

type yielding_kind =
  | Unyielding
  | May_yield
  | Unknown

type expr =
  | Apply of
      { f : Var.t
      ; args : Var.t list
      ; exact : bool (* if true, then # of arguments = # of parameters *)
      ; yielding : yielding_kind
            (* if [Unyielding], the OCaml compiler has proven that this call cannot
           perform an effect that would capture the current continuation
           (see [Instruct.Event_unyielding_call]). It is thus safe to call
           the direct-style version of the function even in CPS context, or
           to run a CPS version of the function to completion from
           direct-style code.
           [May_yield] is always a sound default. The flag applies only to this
           call; it says nothing about the call's result (which may be a
           closure that yields when later applied).
           [Unknown] is used for calls emitted by passes that run after
           [Partial_cps_analysis], which fails if it encounters [Unknown]. *)
      }
  | Block of int * Var.t array * array_or_not * mutability * Block_desc.t
  | Field of Var.t * int * field_type
  | Closure of
      Var.t list * cont * (Optimization_hint.closure_hint option * Parse_info.t option)
  | Constant of constant
  | Prim of prim * prim_arg list
  | Special of special

type instr =
  | Let of Var.t * expr
  | Assign of Var.t * Var.t
  | Set_field of Var.t * int * field_type * Var.t
  | Offset_ref of Var.t * int
  | Array_set of Var.t * Var.t * Var.t
  | Event of Parse_info.t

type last =
  | Return of Var.t
  | Raise of Var.t * [ `Normal | `Notrace | `Reraise ]
  | Stop
  | Branch of cont
  | Cond of Var.t * cont * cont
  | Switch of Var.t * cont array
  | Pushtrap of cont * Var.t * cont
  | Poptrap of cont

type block =
  { params : Var.t list
  ; body : instr list
  ; branch : last
  }

type program =
  { start : Addr.t
  ; blocks : block Addr.Map.t
  ; free_pc : Addr.t
  }

module Print : sig
  type xinstr =
    | Instr of instr
    | Last of last

  val wasm_conversion_name : wasm_conversion -> string

  val expr : Format.formatter -> expr -> unit

  val constant : Format.formatter -> constant -> unit

  val var_list : Format.formatter -> Var.t list -> unit

  val instr : Format.formatter -> instr -> unit

  val block : Format.formatter -> (Addr.t -> xinstr -> string) -> int -> block -> unit

  val program : Format.formatter -> (Addr.t -> xinstr -> string) -> program -> unit

  val last : Format.formatter -> last -> unit

  val cont : Format.formatter -> cont -> unit
end

type 'c fold_blocs = block Addr.Map.t -> Addr.t -> (Addr.t -> 'c -> 'c) -> 'c -> 'c

type fold_blocs_poly = { fold : 'a. 'a fold_blocs } [@@unboxed]

val fold_closures :
     program
  -> (Var.t option -> Var.t list -> cont -> Parse_info.t option -> 'd -> 'd)
  -> 'd
  -> 'd
(** [fold_closures p f init] folds [f] over all closures in the program [p],
    starting from the initial value [init]. For each closure, [f] is called
    with the following arguments: the closure name (enclosed in
    {!Stdlib.Some}), its parameter list, the address and parameter instantiation
    of its first block, the optional closure location and the current accumulator.
    In addition, [f] is called on the initial block [p.start], with
    [None] as the closure name.  All closures in all blocks of [p] are
    included in the fold, not only the ones reachable from
    [p.start]. *)

val fold_closures_innermost_first :
     program
  -> (Var.t option -> Var.t list -> cont -> Parse_info.t option -> 'd -> 'd)
  -> 'd
  -> 'd
(** Similar to {!fold_closures}, but applies the fold function to the
    innermost closures first. Unlike with {!fold_closures}, only the closures
    reachable from [p.start] are considered. *)

val fold_closures_outermost_first :
     program
  -> (Var.t option -> Var.t list -> cont -> Parse_info.t option -> 'd -> 'd)
  -> 'd
  -> 'd
(** Similar to {!fold_closures}, but applies the fold function to the
    outermost closures first. Unlike with {!fold_closures}, only the closures
    reachable from [p.start] are considered. *)

val fold_children : 'c fold_blocs

val fold_children_skip_try_body : 'c fold_blocs

val poptraps : block Addr.Map.t -> Addr.t -> Addr.Set.t

val return_values : program -> Var.Set.t Var.Map.t

val traverse :
  fold_blocs_poly -> (Addr.t -> 'c -> 'c) -> Addr.t -> block Addr.Map.t -> 'c -> 'c

val preorder_traverse :
  fold_blocs_poly -> (Addr.t -> 'c -> 'c) -> Addr.t -> block Addr.Map.t -> 'c -> 'c

val raises_outside_handlers : ?cold:(Var.t -> bool) -> block Addr.Map.t -> Addr.t -> bool
(** Whether the code starting at [pc] (typically, a function body) may
    execute a [Raise] outside of the body of an exception handler,
    ignoring the exceptions [cold] holds of *)

val iter_trap_scopes :
  block Addr.Map.t -> Addr.t -> f:(Addr.t -> Addr.t list -> unit) -> unit
(** [iter_trap_scopes blocks pc ~f] applies [f pc' traps] to each block
    [pc'] reachable from [pc] (typically, a function body), where
    [traps] lists the entry blocks of the bodies of the exception
    handlers whose scope [pc'] is in, innermost first. *)

val last_instr : instr list -> instr option
(** Last instruction of a block body, ignoring events *)

val used_blocks : program -> BitSet.t

val prepend : program -> instr list -> program

val empty : program

val compact : program -> program

val is_empty : program -> bool

val equal : program -> program -> bool

val print_diff : program -> program -> unit

val check_updates : name:string -> program -> program -> updates:int -> unit

val invariant : program -> unit

val cont_equal : cont -> cont -> bool

val cont_compare : cont -> cont -> int
