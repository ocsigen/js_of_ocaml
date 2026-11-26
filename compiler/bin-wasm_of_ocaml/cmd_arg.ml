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

open! Js_of_ocaml_compiler.Stdlib
open Js_of_ocaml_compiler
open Cmdliner

let is_dir_sep = function
  | '/' -> true
  | '\\' when String.equal Filename.dir_sep "\\" -> true
  | _ -> false

let trim_trailing_dir_sep s =
  if String.equal s ""
  then s
  else
    let len = String.length s in
    let j = ref (len - 1) in
    while !j >= 0 && is_dir_sep (String.unsafe_get s !j) do
      decr j
    done;
    if !j >= 0 then String.sub s ~pos:0 ~len:(!j + 1) else String.sub s ~pos:0 ~len:1

let normalize_include_dirs dirs = List.map dirs ~f:trim_trailing_dir_sep

let normalize_effects
    (effects : [ `Disabled | `Cps | `Double_translation | `Jspi | `Native ] option)
    common : Config.effects_backend =
  match effects with
  | None ->
      (* For backward compatibility, consider that [--enable effects] alone means
        [--effects cps] *)
      if List.mem ~eq:String.equal "effects" common.Jsoo_cmdline.Arg.optim.enable
      then `Cps
      else if List.mem ~eq:String.equal "wasi" common.Jsoo_cmdline.Arg.optim.enable
      then `Disabled
      else `Jspi
  | Some ((`Disabled | `Cps | `Double_translation | `Jspi | `Native) as e) -> e

type t =
  { common : Jsoo_cmdline.Arg.t
  ; (* compile option *)
    profile : Profile.t option
  ; runtime_files : string list
  ; runtime_only : bool
  ; output_file : string * bool
  ; input_file : string option
  ; enable_source_maps : bool
  ; sourcemap_root : string option
  ; sourcemap_don't_inline_content : bool
  ; params : (string * string) list
  ; static_env : (string * string) list
  ; include_dirs : string list
  ; effects : Config.effects_backend
  ; shape_files : string list
  ; build_config : bool
  ; apply_build_config : string option
  ; dynlink : bool
  ; no_cmis : bool
  ; export_file : string option
  ; fs_files : string list
  ; target_env : Target_env.t option
  ; fs_external : bool
  }

let set_param =
  let doc = "Set compiler options." in
  let all = List.map (Config.Param.all ()) ~f:(fun (x, _, _) -> x, x) in
  let pair = Arg.(pair ~sep:'=' (enum all) string) in
  let parser s =
    match Arg.conv_parser pair s with
    | Ok (k, v) -> (
        match
          List.find ~f:(fun (k', _, _) -> String.equal k k') (Config.Param.all ())
        with
        | _, _, valid -> (
            match valid v with
            | Ok () -> Ok (k, v)
            | Error msg -> Error (`Msg ("Unexpected VALUE after [=], " ^ msg))))
    | Error _ as e -> e
  in
  let printer = Arg.conv_printer pair in
  let c = Arg.conv (parser, printer) in
  Arg.(value & opt_all (list c) [] & info [ "set" ] ~docv:"PARAM=VALUE" ~doc)

let set_env =
  let doc = "Set environment variable statically." in
  Arg.(
    value
    & opt_all (list (pair ~sep:'=' string string)) []
    & info [ "setenv" ] ~docv:"PARAM=VALUE" ~doc)

let toplevel_section = "OPTIONS (TOPLEVEL)"

let options () =
  let filesystem_section = "OPTIONS (FILESYSTEM)" in
  let runtime_files =
    let doc = "Link JavaScript and WebAssembly files [$(docv)]. " in
    Arg.(value & pos_left ~rev:true 0 filepath [] & info [] ~docv:"RUNTIME_FILES" ~doc)
  in
  let output_file =
    let doc = "Set output file name to [$(docv)]." in
    Arg.(value & opt (some filepath) None & info [ "o" ] ~docv:"FILE" ~doc)
  in
  let input_file =
    let doc = "Compile the bytecode program [$(docv)]. " in
    Arg.(value & pos ~rev:true 0 (some filepath) None & info [] ~docv:"PROGRAM" ~doc)
  in
  let build_config = Jsoo_cmdline.Arg.build_config in
  let apply_build_config = Jsoo_cmdline.Arg.apply_build_config in
  let shape_files =
    let doc = "load shape file [$(docv)]." in
    Arg.(value & opt_all filepath [] & info [ "load-shape" ] ~docv:"FILE" ~doc)
  in
  let profile =
    let doc = "Set optimization profile : [$(docv)]." in
    let profile =
      List.map Profile.all ~f:(fun p -> string_of_int (Profile.to_int p), p)
    in
    Arg.(value & opt (some (enum profile)) None & info [ "opt" ] ~docv:"NUM" ~doc)
  in
  let linkall =
    let doc = "Currently ignored (for compatibility with Js_of_ocaml)." in
    Arg.(value & flag & info [ "linkall" ] ~doc)
  in
  let toplevel =
    let doc =
      "Compile a toplevel and embed necessary cmis (unless '--no-cmis' is provided)."
    in
    Arg.(value & flag & info [ "toplevel" ] ~docs:toplevel_section ~doc)
  in
  let dynlink =
    let doc =
      "Enable dynlink of bytecode files.  Use this if you want to be able to use the \
       Dynlink module. Note that you'll also need to link with \
       'wasm_of_ocaml-compiler.dynlink'."
    in
    Arg.(value & flag & info [ "dynlink" ] ~doc)
  in
  let no_cmis =
    let doc = "Do not include cmis when compiling toplevel." in
    Arg.(value & flag & info [ "nocmis"; "no-cmis" ] ~docs:toplevel_section ~doc)
  in
  let export_file =
    let doc =
      "File containing the list of unit to export in a toplevel, with Dynlink or with \
       --linkall. If absent, all units will be exported."
    in
    Arg.(value & opt (some filepath) None & info [ "export" ] ~docs:toplevel_section ~doc)
  in
  let no_sourcemap =
    let doc = "Disable sourcemap output." in
    Arg.(value & flag & info [ "no-sourcemap"; "no-source-map" ] ~doc)
  in
  let sourcemap =
    let doc = "Output source locations." in
    Arg.(value & flag & info [ "sourcemap"; "source-map"; "source-map-inline" ] ~doc)
  in
  let sourcemap_don't_inline_content =
    let doc = "Do not inline sources in source map." in
    Arg.(value & flag & info [ "source-map-no-source" ] ~doc)
  in
  let sourcemap_root =
    let doc = "root dir for source map." in
    Arg.(value & opt (some dirpath) None & info [ "source-map-root" ] ~doc)
  in
  let include_dirs =
    let doc = "Add [$(docv)] to the list of include directories." in
    Arg.(
      value & opt_all dirpath [] & info [ "I" ] ~docv:"DIR" ~docs:filesystem_section ~doc)
  in
  let fs_files =
    let doc = "Register [$(docv)] to the pseudo filesystem." in
    Arg.(
      value
      & opt_all filepath []
      & info [ "file" ] ~docv:"FILE" ~docs:filesystem_section ~doc)
  in
  let fs_external =
    Arg.(
      value
      & vflag
          true
          [ ( true
            , info
                [ "extern-fs" ]
                ~docs:filesystem_section
                ~doc:
                  "Configure pseudo-filesystem to allow registering files from outside. \
                   (default)" )
          ; ( false
            , info
                [ "no-extern-fs" ]
                ~docs:filesystem_section
                ~doc:
                  "Configure pseudo-filesystem to NOT allow registering files from \
                   outside." )
          ])
  in
  let effects =
    let doc =
      "Select an implementation of effect handlers. [$(docv)] should be one of $(b,jspi) \
       (the default), $(b,cps), $(b,double-translation), $(b,native) or $(b,disabled)."
    in
    Arg.(
      value
      & opt (some (enum Build_info.effects_backends_wasm)) None
      & info [ "effects" ] ~docv:"KIND" ~doc)
  in
  let build_t
      common
      set_param
      set_env
      include_dirs
      fs_files
      fs_external
      profile
      toplevel
      dynlink
      _
      no_cmis
      export_file
      sourcemap
      no_sourcemap
      sourcemap_don't_inline_content
      sourcemap_root
      output_file
      input_file
      runtime_files
      effects
      shape_files
      build_config
      apply_build_config
      target_env =
    let chop_extension s = try Filename.chop_extension s with Invalid_argument _ -> s in
    let common =
      if toplevel
      then
        let open Jsoo_cmdline.Arg in
        { common with
          optim = { common.optim with enable = "toplevel" :: common.optim.enable }
        }
      else common
    in
    match build_config, input_file with
    | false, None -> `Error (true, "required argument PROGRAM is missing")
    | _ ->
        let output_file =
          match input_file with
          | Some input_file -> (
              let ext =
                try
                  snd
                    (List.find
                       ~f:(fun (ext, _) -> Filename.check_suffix input_file ext)
                       [ ".cmo", ".wasmo"; ".cma", ".wasma" ])
                with Not_found -> ".js"
              in
              match output_file with
              | Some s -> s, true
              | None -> chop_extension input_file ^ ext, false)
          | None -> (
              match output_file with
              | Some s -> s, true
              | None -> "a.out.js", false)
        in
        let params : (string * string) list = List.flatten set_param in
        let static_env : (string * string) list = List.flatten set_env in
        let enable_source_maps = (not no_sourcemap) && sourcemap in
        let include_dirs = normalize_include_dirs include_dirs in
        let effects = normalize_effects effects common in
        `Ok
          { common
          ; params
          ; static_env
          ; include_dirs
          ; profile
          ; output_file
          ; input_file
          ; runtime_files
          ; runtime_only = false
          ; enable_source_maps
          ; sourcemap_root
          ; sourcemap_don't_inline_content
          ; effects
          ; shape_files
          ; build_config
          ; apply_build_config
          ; dynlink
          ; no_cmis
          ; export_file
          ; fs_files
          ; target_env
          ; fs_external
          }
  in
  let t =
    Term.(
      const build_t
      $ Lazy.force Jsoo_cmdline.Arg.t
      $ set_param
      $ set_env
      $ include_dirs
      $ fs_files
      $ fs_external
      $ profile
      $ toplevel
      $ dynlink
      $ linkall
      $ no_cmis
      $ export_file
      $ sourcemap
      $ no_sourcemap
      $ sourcemap_don't_inline_content
      $ sourcemap_root
      $ output_file
      $ input_file
      $ runtime_files
      $ effects
      $ shape_files
      $ build_config
      $ apply_build_config
      $ Jsoo_cmdline.Arg.target_env)
  in
  Term.ret t

let options_runtime_only () =
  let runtime_files =
    let doc = "Link JavaScript and WebAssembly files [$(docv)]. " in
    Arg.(value & pos_all filepath [] & info [] ~docv:"RUNTIME_FILES" ~doc)
  in
  let output_file =
    let doc = "Set output file name to [$(docv)]." in
    Arg.(required & opt (some filepath) None & info [ "o" ] ~docv:"FILE" ~doc)
  in
  let no_sourcemap =
    let doc =
      "Don't generate source map. All other source map related flags will be ignored."
    in
    Arg.(value & flag & info [ "no-sourcemap"; "no-source-map" ] ~doc)
  in
  let sourcemap =
    let doc = "Generate source map." in
    Arg.(value & flag & info [ "sourcemap"; "source-map"; "source-map-inline" ] ~doc)
  in
  let sourcemap_don't_inline_content =
    let doc = "Do not inline sources in source map." in
    Arg.(value & flag & info [ "source-map-no-source" ] ~doc)
  in
  let sourcemap_root =
    let doc = "root dir for source map." in
    Arg.(value & opt (some dirpath) None & info [ "source-map-root" ] ~doc)
  in
  let toplevel =
    let doc =
      "Compile a toplevel and embed necessary cmis (unless '--no-cmis' is provided). \
       Exported compilation units can be configured with '--export'.  Note you you'll \
       also need to link against js_of_ocaml-toplevel."
    in
    Arg.(value & flag & info [ "toplevel" ] ~docs:toplevel_section ~doc)
  in
  let include_dirs =
    let doc = "Add [$(docv)] to the list of include directories." in
    Arg.(value & opt_all dirpath [] & info [ "I" ] ~docv:"DIR" ~doc)
  in
  let effects =
    let doc =
      "Select an implementation of effect handlers. [$(docv)] should be one of $(b,jspi) \
       (the default), $(b,cps), $(b,double-translation), $(b,native) or $(b,disabled)."
    in
    Arg.(
      value
      & opt (some (enum Build_info.effects_backends_wasm)) None
      & info [ "effects" ] ~docv:"KIND" ~doc)
  in
  let build_config = Jsoo_cmdline.Arg.build_config in
  let apply_build_config = Jsoo_cmdline.Arg.apply_build_config in
  let build_t
      common
      set_param
      set_env
      include_dirs
      sourcemap
      no_sourcemap
      sourcemap_don't_inline_content
      sourcemap_root
      toplevel
      output_file
      runtime_files
      effects
      build_config
      apply_build_config
      target_env =
    let params : (string * string) list = List.flatten set_param in
    let static_env : (string * string) list = List.flatten set_env in
    let enable_source_maps = (not no_sourcemap) && sourcemap in
    let include_dirs = normalize_include_dirs include_dirs in
    let effects = normalize_effects effects common in
    let common =
      if toplevel
      then
        let open Jsoo_cmdline.Arg in
        { common with
          optim = { common.optim with enable = "toplevel" :: common.optim.enable }
        }
      else common
    in
    `Ok
      { common
      ; params
      ; static_env
      ; include_dirs
      ; profile = None
      ; output_file = output_file, true
      ; input_file = None
      ; runtime_files
      ; runtime_only = true
      ; enable_source_maps
      ; sourcemap_root
      ; sourcemap_don't_inline_content
      ; effects
      ; shape_files = []
      ; build_config
      ; apply_build_config
      ; dynlink = false
      ; no_cmis = false
      ; export_file = None
      ; fs_files = []
      ; target_env
      ; fs_external = true
      }
  in
  let t =
    Term.(
      const build_t
      $ Lazy.force Jsoo_cmdline.Arg.t
      $ set_param
      $ set_env
      $ include_dirs
      $ sourcemap
      $ no_sourcemap
      $ sourcemap_don't_inline_content
      $ sourcemap_root
      $ toplevel
      $ output_file
      $ runtime_files
      $ effects
      $ build_config
      $ apply_build_config
      $ Jsoo_cmdline.Arg.target_env)
  in
  Term.ret t
