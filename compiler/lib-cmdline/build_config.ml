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

open Js_of_ocaml_compiler
open! Stdlib

let print_and_exit keys =
  Printf.printf
    "%s\n"
    (Build_info.to_config_string (Build_info.get_non_default_values keys));
  exit 0

let process target ~target_env ~apply ~print_and_exit:do_print =
  let keys = Build_info.config_keys target in
  Option.iter target_env ~f:Config.set_target_env;
  (match apply with
  | None -> ()
  | Some s -> (
      let entries = Build_info.parse_config_string s in
      match target_env with
      | None -> Build_info.set_values keys entries
      | Some env -> (
          (* Dune builds the runtime with the configuration of the
             executable: keep a target environment given in
             [build_runtime_flags] rather than resetting it to the default. *)
          let env = Target_env.to_string env in
          match
            List.find_map entries ~f:(fun (k, v) ->
                if String.equal k "target-env" then Some v else None)
          with
          | None -> Build_info.set_values keys (("target-env", env) :: entries)
          | Some env' when String.equal env env' -> Build_info.set_values keys entries
          | Some env' ->
              failwith
                (Printf.sprintf
                   "--target-env=%s conflicts with the build configuration \
                    (target-env=%s)"
                   env
                   env'))));
  if do_print then print_and_exit keys
