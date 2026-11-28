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

open Javascript

val enot : expression -> expression
(** Negation of a condition (the result is only meaningful as a condition). *)

val if_statement :
     function_end:(unit -> location)
  -> expression
  -> location
  -> statement * location
  -> bool
  -> statement * location
  -> bool
  -> (statement * location) list

val block : (Javascript.statement * location) list -> Javascript.statement * location

val unblock : Javascript.statement * location -> (Javascript.statement * location) list

val function_body : (statement * location) list -> (statement * location) list

val loop :
     label:Javascript.Label.t option
  -> has_break:bool
  -> (statement * location) list
  -> location
  -> (statement * location) * (statement * location) list
(** [loop ~label ~has_break body loc] is an infinite loop of body [body]. When the body
    starts with an exit test, it becomes the condition of the loop:
    [for(;;){if(c) break; ...}] is turned into [while(!c){...}] and, when
    the loop has no other exit, [for(;;){if(c) return e; ...}] is turned
    into [while(!c){...} return e;], and
    [for(;;){if(c){...; continue;} return e;}] into
    [while(c){...} return e;]. [label] is the label of the loop, if
    any. [has_break] should be [true] if some [break] in [body] may target
    the loop. Returns the loop (without its label) and the statements that should
    follow it. *)

val continues_loop :
  label:Javascript.Label.t option -> (statement * location) list -> bool
(** Whether some [continue] in the given loop body targets the loop, of
    label [label]. *)
