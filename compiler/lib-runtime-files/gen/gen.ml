(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2020 Hugo Heuzard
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

open Js_of_ocaml_compiler.Stdlib

let read_file f =
  try
    let ic = open_in_bin f in
    let n = in_channel_length ic in
    let s = Bytes.create n in
    really_input ic s 0 n;
    close_in ic;
    Bytes.unsafe_to_string s
  with e ->
    failwith (Printf.sprintf "Cannot read content of %s.\n%s" f (Printexc.to_string e))

let to_ident s =
  match
    String.map (String.uncapitalize_ascii s) ~f:(function
      | 'a' .. 'z' as c -> c
      | 'A' .. 'Z' as c -> c
      | '0' .. '9' as c -> c
      | _ -> '_')
  with
  | "effect" -> "effect_"
  | x -> x

let rec list_product l =
  match l with
  | [] -> [ [] ]
  | (key, values) :: xs ->
      let tail = list_product xs in
      List.concat_map values ~f:(fun v -> List.map tail ~f:(fun l -> (key, v) :: l))

let check_configuration ~target_env fragments =
  Js_of_ocaml_compiler.Linker.reset ();
  List.iter fragments ~f:(fun (filename, frags) ->
      Js_of_ocaml_compiler.Linker.load_fragments ~target_env ~filename frags);
  let linkinfos = Js_of_ocaml_compiler.Linker.init () in
  let prov = Js_of_ocaml_compiler.Linker.list_all () in
  let _linkinfos, missing = Js_of_ocaml_compiler.Linker.resolve_deps linkinfos prov in
  Js_of_ocaml_compiler.Linker.check_deps ();
  assert (StringSet.is_empty missing)

(* Check the runtime files in every configuration and target environment.
   This is slow, so it is done by a separate rule, which nothing depends on. *)
let check files =
  let fragments =
    List.map files ~f:(fun f -> f, Js_of_ocaml_compiler.Linker.Fragment.parse_file f)
  in
  let keys = Js_of_ocaml_compiler.Build_info.config_keys `JavaScript in
  let variants =
    list_product
      (List.map keys ~f:(fun key ->
           let name = Js_of_ocaml_compiler.Build_info.config_key_name key in
           let values = Js_of_ocaml_compiler.Build_info.config_key_values key in
           name, values))
  in
  List.iter variants ~f:(fun setup ->
      Js_of_ocaml_compiler.Build_info.set_values keys setup;
      List.iter Js_of_ocaml_compiler.Target_env.all ~f:(fun target_env ->
          check_configuration ~target_env fragments));
  Js_of_ocaml_compiler.Warning.process_warnings ()

let generate files =
  let files =
    List.map files ~f:(fun f ->
        let name = Filename.basename f in
        let content = read_file f in
        let fragments =
          Js_of_ocaml_compiler.Linker.Fragment.parse_builtin
            (Js_of_ocaml_compiler.Builtins.File.create ~name:("+" ^ name) ~content)
        in
        f, name, content, fragments)
  in
  (* Check the default configuration, which most tests use: an error there
     stops the build before the tests run, rather than making each of them
     fail. *)
  Js_of_ocaml_compiler.Config.set_effects_backend `Disabled;
  check_configuration
    ~target_env:Js_of_ocaml_compiler.Target_env.Isomorphic
    (List.map files ~f:(fun (f, _, _, fragments) -> f, fragments));
  Js_of_ocaml_compiler.Warning.process_warnings ();
  List.iter files ~f:(fun (_, name, content, fragments) ->
      let fragments = List.map fragments ~f:Js_of_ocaml_compiler.Linker.Fragment.pack in
      Printf.printf
        {|
let %s = Js_of_ocaml_compiler.Builtins.register
  ~name:%S
  ~content:{frag|%s|frag}
  ~fragments:(Some %S)
|}
        (to_ident (Filename.chop_extension name))
        name
        content
        (Marshal.to_string fragments []))

let main () =
  Js_of_ocaml_compiler.Warning.werror := true;
  Js_of_ocaml_compiler.Warning.enable `Unused_js_variable;
  Js_of_ocaml_compiler.Config.set_target `JavaScript;
  let () = set_binary_mode_out stdout true in
  match List.tl (Array.to_list Sys.argv) with
  | "--check" :: files -> check (List.sort_uniq ~cmp:String.compare files)
  | files -> generate (List.sort_uniq ~cmp:String.compare files)

(* Report errors the way the compiler does, rather than as an uncaught
   exception, which escapes the message *)
let () =
  try main ()
  with Failure s ->
    Format.eprintf "%s: Error: %s@." Sys.argv.(0) s;
    exit 1
