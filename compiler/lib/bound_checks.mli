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

val f :
     ?arrays:bool
  -> ?bigarray_type:(Code.Var.t -> Optimization_hint.Bigarray.t option)
  -> ranges:Int_range.t
  -> Code.program
  -> Code.program
(** Remove the bound checks of array, string and bigarray accesses whose index
    the range analysis proves to be valid. Bigarray accesses are only
    considered when [bigarray_type] is given: it returns the type of a
    bigarray, when known, for accesses without a hint. The checks of array
    accesses are kept when [arrays] is [false] (default [true]): the
    analysis assumes that the length of an array never changes. *)
