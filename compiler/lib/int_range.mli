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

(** Integer range analysis *)

type t

val f :
     global_flow_state:Global_flow.state
  -> global_flow_info:Global_flow.info
  -> Code.program
  -> t
(** Compute a range for each integer variable of the program *)

val fast : Code.program -> t
(** A cheaper and less precise analysis, to remove bound checks
    ({!valid_index}): it does not use the global flow analysis, only looks
    at the functions which access an array or a string, and computes the
    ranges in a single pass, without fixpoint. {!cannot_overflow} should not
    be used on the result. *)

val cannot_overflow : t -> Code.Var.t -> bool
(** Whether the value of this variable is computed without overflow. For a
    logical shift right, whether the result is a valid integer, which is not
    the case when a negative integer is shifted by 0. *)

val valid_index : t -> at:Code.Var.t -> obj:Code.Var.t -> Code.prim_arg -> bool
(** [valid_index st ~at ~obj i] tells whether [i] is a valid index of the
    array, string or C-layout bigarray [obj] where [at] is defined *)

val valid_constant_index : t -> at:Code.Var.t -> length:int -> Code.prim_arg -> bool
(** [valid_constant_index st ~at ~length i] tells whether [i] is between [0]
    and [length - 1] where [at] is defined. This is for an access to a
    constant, which the JavaScript backend passes directly to the
    primitive. *)

(** The primitives which check an index, their first two arguments being the
    accessed object and the index *)
type access =
  | Array_access  (** Returns the array *)
  | String_access of string  (** The corresponding unchecked primitive *)
  | Bigarray_access
      (** A bigarray with one dimension; the hint of the primitive tells
          whether the access is checked *)
  | C_bigarray_access of string
      (** A C-layout bigarray with one dimension (JavaScript, with the
          bytecode hints of OCaml 5.6); the corresponding unchecked
          primitive *)

val access : string -> access option

val may_overflow_prim : string -> bool
(** The arithmetic primitives which may overflow: {!cannot_overflow} only
    holds for their result when they do not *)
