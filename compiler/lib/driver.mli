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

open Stdlib

type optimized_result =
  { program : Code.program
  ; variable_uses : Deadcode.variable_uses
  ; trampolined_calls : Effects.trampolined_calls
  ; in_cps : Effects.in_cps
  ; deadcode_sentinel : Code.Var.t
  ; shapes : Shape.t StringMap.t
  ; raising : Raising_calls.t
  }

val optimize_for_wasm :
     shapes:bool
  -> profile:Profile.t
  -> Code.program
  -> optimized_result * (Global_flow.state * Global_flow.info)

val f :
     ?standalone:bool
  -> ?wrap_with_fun:[ `Iife | `Anonymous | `Named of string ]
  -> ?profile:Profile.t
  -> ?shapes:bool
  -> ?named_value_lookups_known:bool
  -> link:[ `All | `All_from of string list | `Needed | `No ]
  -> source_map:bool
  -> formatter:Pretty_print.t
  -> Code.program
  -> Source_map.info * Shape.t StringMap.t
(** [named_value_lookups_known] (default [false]) states that all the
    names looked up with [caml_named_value] are known, so that the
    registrations of other names can be removed (see {!Specialize_js.f}).
    This only holds for a whole-program executable that cannot load code
    later (no toplevel, no dynlink). *)

val f' :
     ?standalone:bool
  -> ?wrap_with_fun:[ `Iife | `Anonymous | `Named of string ]
  -> ?profile:Profile.t
  -> link:[ `All | `All_from of string list | `Needed | `No ]
  -> Pretty_print.t
  -> Code.program
  -> unit

val from_string :
     prims:string array
  -> debug:Instruct.debug_event list array
  -> string
  -> Pretty_print.t
  -> unit

val link_and_pack :
     ?standalone:bool
  -> ?wrap_with_fun:[ `Iife | `Anonymous | `Named of string ]
  -> ?link:[ `All | `All_from of string list | `Needed | `No ]
  -> Javascript.statement_list
  -> Javascript.statement_list

val simplify_js : Javascript.statement_list -> Javascript.statement_list

val name_variables : Javascript.statement_list -> Javascript.statement_list

val configure : Pretty_print.t -> unit
