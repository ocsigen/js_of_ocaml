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

val process :
     [ `JavaScript | `Wasm ]
  -> target_env:Js_of_ocaml_compiler.Target_env.t option
  -> apply:string option
  -> print_and_exit:bool
  -> unit
(** [process target ~target_env ~apply ~print_and_exit] sets the target
    environment given on the command line, optionally parses and applies a
    build config string, then optionally prints the current config and exits.
    A target environment given on the command line is kept when the build
    config does not set one, and must agree with it otherwise. *)
