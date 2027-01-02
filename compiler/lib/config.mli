(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2013 Hugo Heuzard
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

module Flag : sig
  val available : unit -> string list

  val find : string -> bool

  val set : string -> bool -> unit

  val deadcode : unit -> bool

  val globaldeadcode : unit -> bool

  val optcall : unit -> bool

  val shortvar : unit -> bool

  val compact : unit -> bool

  val inline : unit -> bool

  val lcm : unit -> bool

  val clone_higher_order : unit -> bool

  val int_range : unit -> bool

  val share_constant : unit -> bool

  val staticeval : unit -> bool

  val cond_propagation : unit -> bool

  val effects : unit -> bool

  val oxcaml_use_unyielding_debuginfo_for_effect_cps : unit -> bool
  (** Whether to take advantage of the per-call-site "unyielding call"
      information recorded in bytecode debug events by the OxCaml compiler.
      Only used with the double-translation effects backend. *)

  val genprim : unit -> bool

  val strictmode : unit -> bool

  val compact_vardecl : unit -> bool

  val constant_sinking : unit -> bool

  val var_coalescing : unit -> bool

  val wasm_var_coalescing : unit -> bool

  val wasm_local_sink : unit -> bool

  val wasm_cast_reuse : unit -> bool

  val debugger : unit -> bool

  val pretty : unit -> bool

  val stable_var : unit -> bool

  val debuginfo : unit -> bool

  val excwrap : unit -> bool

  val exn_sentinel : unit -> bool

  val improved_stacktrace : unit -> bool

  val inline_callgen : unit -> bool

  val safe_string : unit -> bool

  val introspection : unit -> bool
  (** Introcaml: attach their descriptor to allocated blocks and embed the
      block descriptors, so that [Introspect] can print values. Only enabled
      by default when the compiler supports introspection. *)

  val use_js_string : unit -> bool

  val check_magic : unit -> bool

  val header : unit -> bool

  val auto_link : unit -> bool

  val es6 : unit -> bool

  val load_shapes_auto : unit -> bool

  val toplevel : unit -> bool

  val wasi : unit -> bool

  val split_toplevel : unit -> bool

  val enable : string -> unit

  val disable : string -> unit
end

(** This module contains parameters that may be modified through command-line flags. *)
module Param : sig
  val set : string -> string -> unit

  val all : unit -> (string * string * (string -> (unit, string) Result.t)) list

  val switch_max_case : unit -> int

  val inlining_limit : unit -> int

  val functor_inlining_limit : unit -> int

  val tailcall_max_depth : unit -> int

  val constant_list_max_length : unit -> int

  val expression_max_depth : unit -> int

  val labelled_block_max_depth : unit -> int

  val break_sinking_max_depth : unit -> int

  val toplevel_split_size : unit -> int

  type tc =
    | TcNone
    | TcTrampoline

  (* | TcWhile *)
  val tailcall_optim : unit -> tc

  val clone_higher_order_budget : unit -> int

  val lambda_lifting_threshold : unit -> int

  val lambda_lifting_baseline : unit -> int
end

(****)

(** {2 Parameters that are constant across a program run} *)

(** These parameters should be set at most once at the beginning of the program. *)

val target : unit -> [ `JavaScript | `Wasm ]

val set_target : [ `JavaScript | `Wasm ] -> unit

type effects_backend =
  [ `Disabled
  | `Cps
  | `Double_translation
  | `Jspi
  | `Native
  ]

val effects : unit -> effects_backend

val set_effects_backend : effects_backend -> unit

val target_env : unit -> Target_env.t

val set_target_env : Target_env.t -> unit

(** {2 Build-time properties of the compiler} *)

val oxcaml : bool
(** Whether the compiler was built with OxCaml. *)

val introspect : bool
(** Whether the compiler was built with an OCaml supporting introspection
    (Introcaml), see the [introspect] flag in [//If:] runtime directives. *)
