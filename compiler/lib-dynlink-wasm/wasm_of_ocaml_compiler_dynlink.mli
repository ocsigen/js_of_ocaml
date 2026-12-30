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

val loadfile : string -> unit
(** [loadfile filename] dynamically loads a pre-compiled [.wasmo/.wasma] file.

    Raises [Failure] if the file cannot be read or the module cannot be
    instantiated. *)

type compiled =
  { binary : string  (** Its wasm module. *)
  ; fragments : string option
        (** The JavaScript source of its primitives, if it has any. *)
  }
(** A phrase compiled by the toplevel. *)

val run : compiled -> Obj.t
(** [run compiled] runs a phrase: it registers its primitives, then loads its
    module, which runs its code and returns its result. *)

val set_toplevel_hook : (compiled -> Obj.t) -> unit
(** [set_toplevel_hook f] makes the toplevel call [f], instead of [run], with
    each phrase it compiles, when it would run it. A program can then save the
    phrases, to [run] them in another instance of the same program. *)
