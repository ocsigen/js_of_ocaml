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

val init : unit -> unit

val start : unit -> Code_generation.context

val f :
     profile:Profile.t
  -> context:Code_generation.context
  -> unit_name:string option
  -> Code.program
  -> live_vars:int array
  -> in_cps:Effects.in_cps
  -> deadcode_sentinel:Code.Var.t
  -> global_flow_data:Global_flow.state * Global_flow.info
  -> Wasm_ast.var * (string * Javascript.expression) list

val add_start_function : context:Code_generation.context -> Wasm_ast.var -> unit

val add_init_function :
     context:Code_generation.context
  -> fs_init:(string * string list) list
       (** Primitives to call first, with their arguments, to set up the pseudo filesystem *)
  -> to_link:string list
  -> unit

val add_missing_primitives :
  context:Code_generation.context -> (string * int) list -> unit

val output : out_channel -> context:Code_generation.context -> unit

val wasm_output :
     out_channel
  -> opt_source_map_file:string option
  -> context:Code_generation.context
  -> unit

val compile :
     unit_name:string option
  -> Code.program
  -> string * (string * Javascript.expression) list

val from_string :
     prims:string array
  -> debug:Instruct.debug_event list array
  -> unit_name:string option
  -> string
  -> string * (string * Javascript.expression) list
