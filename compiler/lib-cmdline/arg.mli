(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2014 Hugo Heuzard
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

type 'a on_off =
  { enable : 'a
  ; disable : 'a
  }

type t =
  { debug : string list on_off
  ; optim : string list on_off
  ; quiet : bool
  ; werror : bool
  ; warnings : (bool * Js_of_ocaml_compiler.Warning.t) list
  ; custom_header : string option
  }

val target_env : Js_of_ocaml_compiler.Target_env.t option Cmdliner.Term.t

val build_config : bool Cmdliner.Term.t

val apply_build_config : string option Cmdliner.Term.t

val set_param : (string * string) list list Cmdliner.Term.t

val fs_external : ?docs:string -> unit -> bool Cmdliner.Term.t
(** [--extern-fs] / [--no-extern-fs], listed in the section [docs] of the manual *)

val t : t Cmdliner.Term.t Lazy.t

val eval : t -> unit
