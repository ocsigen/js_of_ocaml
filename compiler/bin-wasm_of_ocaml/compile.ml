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
open Wasm_of_ocaml_compiler

let times = Debug.find "times"

let binaryen_times = Debug.find "binaryen-times"

let debug_mem = Debug.find "mem"

let debug_wat = Debug.find "wat"

let () = Sys.catch_break true

let update_sourcemap ~sourcemap_root ~sourcemap_don't_inline_content sourcemap_file =
  if Option.is_some sourcemap_root || not sourcemap_don't_inline_content
  then (
    let open Source_map in
    let source_map =
      match Source_map.of_file sourcemap_file with
      | Index _ -> assert false
      | Standard sm -> sm
    in
    assert (List.is_empty (Option.value source_map.sources_content ~default:[]));
    (* Add source file contents to source map *)
    let sources_content =
      if sourcemap_don't_inline_content
      then None
      else
        Some
          (List.map source_map.sources ~f:(fun file ->
               if String.equal file Wasm_source_map.blackbox_filename
               then
                 Some (Source_map.Source_content.create Wasm_source_map.blackbox_contents)
               else if Sys.file_exists file && not (Sys.is_directory file)
               then Some (Source_map.Source_content.create (Fs.read_file file))
               else None))
    in
    let source_map =
      { source_map with
        sources_content
      ; sourceroot =
          (if Option.is_some sourcemap_root then sourcemap_root else source_map.sourceroot)
      ; ignore_list =
          (if
             List.mem
               ~eq:String.equal
               Wasm_source_map.blackbox_filename
               source_map.sources
           then [ Wasm_source_map.blackbox_filename ]
           else [])
      }
    in
    Source_map.to_file (Standard source_map) sourcemap_file)

let opt_with action x f =
  match x with
  | None -> f None
  | Some x -> action x (fun y -> f (Some y))

let preprocessor_variables () =
  (* Keep this variables in sync with gen/gen.ml *)
  [ ( "effects"
    , Wax_link.String
        ((match Config.effects () with
           | `Disabled when not (Config.Flag.wasi ()) ->
               (* We are using the same runtime
                  [runtime-standard.wasm] in both cases. *)
               `Jspi
           | (`Disabled | `Jspi | `Cps | `Double_translation | `Native) as e -> e)
        |> Build_info.string_of_effects_backend) )
  ; "wasi", Wax_link.Bool (Config.Flag.wasi ())
  ]

let with_runtime_files ~runtime_wasm_files f =
  let inputs =
    List.map
      ~f:(fun file -> { Wax_link.module_name = "env"; file; source = File })
      runtime_wasm_files
  in
  Wax_link.with_preprocessed_files ~variables:(preprocessor_variables ()) ~inputs f

let build_runtime () =
  let variables = preprocessor_variables () in
  match
    (* The precompiled runtimes are not optimized if Binaryen was not
       available when building wasm_of_ocaml. If it has been installed
       since, we build an optimized runtime instead. *)
    if (not Runtime_files.runtimes_optimized) && Binaryen.available ()
    then (
      Warning.warn
        `Unoptimized_runtime
        "wasm_of_ocaml was built without Binaryen: an optimized runtime is built each \
         time a program is linked. Reinstall wasm_of_ocaml-compiler to avoid this.@.";
      None)
    else
      List.find_opt Runtime_files.precompiled_runtimes ~f:(fun (flags, _) ->
          assert (List.length flags = List.length variables);
          List.equal
            ~eq:(fun (k1, v1) (k2, v2) ->
              assert (String.equal k1 k2);
              Wax_link.value_equal v1 v2)
            flags
            variables)
  with
  | Some (_, contents) -> contents
  | None ->
      (* Build the runtime from its sources: the [.wat] modules together with
         the binary implementation modules they import from ([wasm_files]).
         The latter are detected as binary and passed through the preprocessor
         unchanged. *)
      let inputs =
        List.map
          ~f:(fun (module_name, contents) ->
            { Wax_link.module_name
            ; file = module_name ^ ".wat"
            ; source = Contents contents
            })
          (if Config.Flag.wasi ()
           then ("libc", Runtime_files.wasi_libc) :: Runtime_files.wat_files
           else Runtime_files.wat_files @ Runtime_files.wasm_files)
      in
      Fs.with_intermediate_file (Filename.temp_file "runtime" ".wasm")
      @@ fun runtime_file ->
      Runtime.build
        ~opt_options:[ "-g"; "-O2" ]
        ~variables
        ~allowed_imports:
          (Some
             (if Config.Flag.wasi ()
              then [ "wasi_snapshot_preview1"; "OCaml" ]
              else
                [ "bindings"
                ; "Math"
                ; "js"
                ; "wasm:js-string"
                ; "wasm:text-encoder"
                ; "wasm:text-decoder"
                ]))
        ~inputs
        ~output_file:runtime_file;
      Fs.read_file runtime_file

let runtime_input contents =
  { Wasm_link.module_name = "env"
  ; file = "runtime.wasm"
  ; code = Some contents
  ; opt_source_map = None
  }

(* Link the runtime and the compiled code with our linker, which also
   removes dead code. When building a dynamically linkable module, all
   exports are kept, since code loaded later may use them; only the code
   unreachable from them is removed (such as unused imports of extra
   runtime files). *)
let link_and_remove_dead_code
    ~dynlink
    ~eliminate_duplicates
    ~opt_sourcemap
    ~runtime
    ~runtime_inputs
    wat_files
    output_file =
  let t = Timer.make () in
  let tmp_buf = Buffer.create 10000 in
  let load_source_map =
    Option.map ~f:(fun _ -> Source_map.Standard.of_file ~tmp_buf) opt_sourcemap
  in
  let { Wasm_link.source_map; imports } =
    Wasm_link.f
      ~remove_dead_code:dynlink
      ?dependencies:
        (if dynlink
         then None
         else
           Some
             (Wasm_link.parse_dependencies
                (if Config.Flag.wasi ()
                 then Runtime_files.wasi_dependencies
                 else Runtime_files.dependencies)))
      ~names:(Config.Flag.pretty ())
      ~eliminate_duplicates
      (runtime_input runtime
       :: List.map ~f:(Runtime.link_input ?load_source_map) runtime_inputs
      @ List.map
          ~f:(fun (file, source_map_file) ->
            Runtime.link_input
              ?load_source_map
              { Binaryen.module_name = "OCaml"; file; source_map_file })
          wat_files)
      ~output_file
  in
  Option.iter
    ~f:(fun sourcemap_file ->
      Source_map.to_file
        ~rewrite_paths:false
        (Standard (Source_map.to_standard source_map))
        sourcemap_file)
    opt_sourcemap;
  if binaryen_times () then Format.eprintf "  wasm link: %a@." Timer.print t;
  if dynlink
  then Linker.list_all ()
  else
    let imported =
      List.fold_left
        ~f:(fun s (module_, name) ->
          if String.equal module_ "js" then StringSet.add name s else s)
        ~init:StringSet.empty
        imports
    in
    StringSet.inter imported (Linker.list_all ())

let link_and_optimize
    ~profile
    ~sourcemap_root
    ~sourcemap_don't_inline_content
    ~opt_sourcemap
    ~dynlink
    runtime_wasm_files
    wat_files
    output_file =
  let runtime = build_runtime () in
  with_runtime_files ~runtime_wasm_files
  @@ fun runtime_inputs ->
  let link ~opt_sourcemap output_file =
    link_and_remove_dead_code
      ~dynlink
      ~eliminate_duplicates:(not (Binaryen.optimizes profile))
      ~opt_sourcemap
      ~runtime
      ~runtime_inputs
      wat_files
      output_file
  in
  Binaryen.warn_if_unavailable profile;
  let primitives =
    if not (Binaryen.optimizes profile)
    then
      (* No wasm-opt: we rely on our own passes instead *)
      link ~opt_sourcemap output_file
    else
      Fs.with_intermediate_file (Filename.temp_file "linked" ".wasm")
      @@ fun linked_file ->
      opt_with
        Fs.with_intermediate_file
        (Option.map ~f:(fun _ -> Filename.temp_file "linked" ".wasm.map") opt_sourcemap)
      @@ fun linked_sourcemap ->
      let primitives = link ~opt_sourcemap:linked_sourcemap linked_file in
      let t = Timer.make ~get_time:Unix.time () in
      Binaryen.optimize
        ~profile
        ~reorder_functions:true
        ~opt_input_sourcemap:linked_sourcemap
        ~opt_output_sourcemap:opt_sourcemap
        ~input_file:linked_file
        ~output_file
        ();
      if binaryen_times () then Format.eprintf "  binaryen opt: %a@." Timer.print t;
      primitives
  in
  Option.iter
    ~f:(update_sourcemap ~sourcemap_root ~sourcemap_don't_inline_content)
    opt_sourcemap;
  primitives

let link_runtime ~profile runtime_wasm_files output_file =
  if List.is_empty runtime_wasm_files
  then Fs.write_file ~name:output_file ~contents:(build_runtime ())
  else
    Fs.with_intermediate_file (Filename.temp_file "extra_runtime" ".wasm")
    @@ fun extra_runtime ->
    (with_runtime_files ~runtime_wasm_files
    @@ fun runtime_inputs ->
    let link ?remove_dead_code output_file =
      Runtime.link
        ?remove_dead_code
        ~inputs:(List.map ~f:Runtime.link_input runtime_inputs)
        ~output_file
        ()
    in
    if Binaryen.available ()
    then (
      Fs.with_intermediate_file (Filename.temp_file "merged_runtime" ".wasm")
      @@ fun temp_file ->
      link temp_file;
      Binaryen.optimize
        ~profile
        ~opt_input_sourcemap:None
        ~opt_output_sourcemap:None
        ~input_file:temp_file
        ~output_file:extra_runtime
        ())
    else
      (* Without Binaryen, the imports which are not used are removed by
         the linker: they may not be provided by the runtime *)
      link ~remove_dead_code:true extra_runtime);
    Runtime.link
      ~inputs:
        [ runtime_input (build_runtime ())
        ; Runtime.link_input
            { Binaryen.module_name = "env"; file = extra_runtime; source_map_file = None }
        ]
      ~output_file
      ()

let generate_prelude ~out_file =
  Filename.gen_file out_file
  @@ fun ch ->
  let code, uinfo = Parse_bytecode.predefined_exceptions () in
  let profile = Profile.O1 in
  let ( Driver.
          { program
          ; variable_uses
          ; in_cps
          ; deadcode_sentinel
          ; shapes = _
          ; trampolined_calls = _
          ; raising = _
          }
      , global_flow_data ) =
    Driver.optimize_for_wasm ~profile ~shapes:false code
  in
  let context = Generate.start () in
  let _ =
    Generate.f
      ~profile
      ~context
      ~unit_name:(Some "prelude")
      ~live_vars:variable_uses
      ~in_cps
      ~deadcode_sentinel
      ~global_flow_data
      program
  in
  Generate.wasm_output ch ~opt_source_map_file:None ~context;
  uinfo

let build_prelude z =
  Fs.with_intermediate_file (Filename.temp_file "prelude" ".wasm")
  @@ fun prelude_file ->
  let uinfo = generate_prelude ~out_file:prelude_file in
  Zip.add_file z ~name:"prelude.wasm" ~file:prelude_file;
  uinfo

let build_js_runtime ~primitives ?(esm = false) ?runtime_arguments () =
  (* The JavaScript part of the runtime, and the loader applied to the
     primitives. [Link.output_js] resets the variable counter, so each output
     needs its own program. *)
  let runtime () =
    let always_required_js, primitives =
      let l =
        StringSet.fold
          (fun nm l ->
            let id = Utf8_string.of_string_exn nm in
            Javascript.Property (PNI id, EVar (S { name = id; var = None; loc = N })) :: l)
          primitives
          []
      in
      match
        List.split_last
        @@ Driver.link_and_pack
             ~link:`Needed
             [ Javascript.Return_statement (Some (EObj l), N), N ]
      with
      | Some x -> x
      | None -> assert false
    in
    let primitives =
      match primitives with
      | Javascript.Expression_statement e, N -> e
      | _ -> assert false
    in
    let init_fun =
      match
        Parse_js.parse
          `Script
          (Parse_js.Lexer.of_string
             (if Config.Flag.wasi ()
              then Runtime_files.js_wasi_launcher
              else Runtime_files.js_launcher))
      with
      | [ (Expression_statement f, _) ] -> f
      | _ -> assert false
    in
    always_required_js, Javascript.call init_fun [ primitives ] N
  in
  match runtime_arguments with
  | None ->
      (* The runtime is linked later: [runtime.js] for a script, and
         [runtime-module.js], with the loader bound to a variable, for an
         ES module (see [Link.link]). *)
      let script =
        let always_required_js, launcher = runtime () in
        Link.output_js
          (always_required_js @ [ Javascript.Expression_statement launcher, Javascript.N ])
      in
      let module_ =
        let always_required_js, launcher = runtime () in
        Link.output_js
          (always_required_js
          @ [ ( Javascript.variable_declaration
                  [ ( Javascript.ident (Utf8_string.of_string_exn Link.launcher_var)
                    , (launcher, Javascript.N) )
                  ]
              , Javascript.N )
            ])
      in
      script, Some module_
  | Some runtime_arguments ->
      let always_required_js, launcher = runtime () in
      ( Link.output_js
          ((if esm then Link.esm_prelude else [])
          @ always_required_js
          @ Link.launch ~esm ~launcher ~runtime_arguments)
      , None )

let add_source_map sourcemap_don't_inline_content z opt_source_map =
  let sm =
    match opt_source_map with
    | `File opt_file -> Option.map ~f:Source_map.of_file opt_file
    | `Source_map sm -> Some sm
  in
  Option.iter sm ~f:(fun sm ->
      Zip.add_entry z ~name:"source_map.map" ~contents:(Source_map.to_string sm);
      if not sourcemap_don't_inline_content
      then
        Wasm_source_map.iter_sources sm (fun i j file ->
            if Sys.file_exists file && not (Sys.is_directory file)
            then
              let sm = Fs.read_file file in
              Zip.add_entry
                z
                ~name:(Link.source_name i j file)
                ~contents:(Yojson.Basic.to_string (`String sm))))

let merge_shape a b = StringMap.union (fun _name _s1 _s2 -> assert false) a b

let sexp_of_shapes s =
  StringMap.bindings s
  |> List.map ~f:(fun (name, shape) ->
      Sexp.List [ Atom name; Atom (Shape.to_string shape) ])

let string_of_shapes s = Sexp.List (sexp_of_shapes s) |> Sexp.to_string

let run
    { Cmd_arg.common
    ; profile
    ; runtime_only
    ; runtime_files
    ; input_file
    ; output_file
    ; enable_source_maps
    ; params
    ; static_env
    ; include_dirs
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
    ; esm
    } =
  Config.set_target `Wasm;
  Jsoo_cmdline.Arg.eval common;
  Config.set_effects_backend effects;
  Jsoo_cmdline.Build_config.process
    `Wasm
    ~target_env
    ~apply:apply_build_config
    ~print_and_exit:build_config;
  let target_env = Config.target_env () in
  (* [--toplevel] is turned into a config flag (see {!Cmd_arg}), so that it is
     also picked up when it comes through [--apply-build-config] (e.g. when dune
     compiles the library dependencies of a toplevel). *)
  let toplevel = Config.Flag.toplevel () in
  Generate.init ();
  List.iter shape_files ~f:(fun s ->
      let z = Zip.open_in s in
      if Zip.has_entry z ~name:"shapes.sexp"
      then
        let s = Zip.read_entry z ~name:"shapes.sexp" in
        match Sexp.from_string s with
        | List l ->
            List.iter l ~f:(function
              | Sexp.List [ Atom name; Atom shape ] ->
                  Shape.Store.set ~name (Shape.of_string shape)
              | _ -> ())
        | _ -> ());
  let output_file = fst output_file in
  if debug_mem () then Debug.start_profiling output_file;
  List.iter params ~f:(fun (s, v) -> Config.Param.set s v);
  List.iter static_env ~f:(fun (s, v) -> Eval.set_static_env s v);
  let t = Timer.make () in
  let include_dirs =
    List.filter_map (include_dirs @ [ "+stdlib/" ]) ~f:(fun d -> Findlib.find [] d)
  in
  let exported_unit =
    match export_file with
    | None -> None
    | Some file ->
        if not (Sys.file_exists file)
        then failwith (Printf.sprintf "export file %S does not exist" file);
        let ic = open_in_text file in
        let t = String.Hashtbl.create 17 in
        (try
           while true do
             String.Hashtbl.add t (String.trim (In_channel.input_line_exn ic)) ()
           done;
           assert false
         with End_of_file -> ());
        close_in ic;
        Some (String.Hashtbl.fold (fun cmi () acc -> cmi :: acc) t [])
  in
  let runtime_wasm_files, runtime_js_files =
    List.partition runtime_files ~f:(fun name ->
        List.exists
          ~f:(fun s -> Filename.check_suffix name s)
          [ ".wasm"; ".wat"; ".wast" ])
  in
  let runtime_js_files, builtin =
    List.partition_map runtime_js_files ~f:(fun name ->
        match Builtins.find name with
        | Some t -> Right t
        | None -> Left name)
  in
  let t1 = Timer.make () in
  let builtin = Js_of_ocaml_compiler_runtime_files.runtime @ builtin in
  List.iter builtin ~f:(fun t ->
      let filename = Builtins.File.name t in
      let runtimes = Linker.Fragment.parse_builtin t in
      Linker.load_fragments ~target_env ~filename runtimes);
  Linker.load_files ~target_env runtime_js_files;
  Linker.check_deps ();
  if times () then Format.eprintf "  parsing js: %a@." Timer.print t1;
  if times () then Format.eprintf "Start parsing...@.";
  let need_debug = enable_source_maps || Config.Flag.debuginfo () in
  let check_debug (one : Parse_bytecode.one) =
    if
      (not runtime_only)
      && enable_source_maps
      && Parse_bytecode.Debug.is_empty one.debug
      && not (Code.is_empty one.code)
    then
      Warning.warn
        `Missing_debug_event
        "'--source-map' is enabled but the bytecode program was compiled with no \
         debugging information.\n\
         Warning: Consider passing '-g' option to ocamlc.\n\
         %!"
  in
  let profile =
    match profile with
    | Some p -> p
    | None -> Profile.O1
  in
  let env_instr () =
    List.map static_env ~f:(fun (k, v) ->
        Primitive.add_external "caml_set_static_env";
        Code.(
          Let
            ( Var.fresh ()
            , Prim (Extern ("caml_set_static_env", None), [ Pc (String k); Pc (String v) ])
            )))
  in
  let output (one : Parse_bytecode.one) ~unit_name ~wat_file ~file ~opt_source_map_file =
    check_debug one;
    let standalone = Option.is_none unit_name in
    (* Seed the runtime environment with the --setenv bindings, so that
       lookups that are not statically evaluated still see them. As in
       js_of_ocaml, this is done in each compilation unit, so that it also
       works with separate compilation. *)
    let code = Code.prepend one.code (env_instr ()) in
    let ( Driver.
            { program
            ; variable_uses
            ; in_cps
            ; deadcode_sentinel
            ; shapes
            ; trampolined_calls = _
            ; raising = _
            }
        , global_flow_data ) =
      Driver.optimize_for_wasm ~profile ~shapes:true code
    in
    StringMap.iter (fun name shape -> Shape.Store.set ~name shape) shapes;
    let context = Generate.start () in
    let toplevel_name, generated_js =
      Generate.f
        ~profile
        ~context
        ~unit_name
        ~live_vars:variable_uses
        ~in_cps
        ~deadcode_sentinel
        ~global_flow_data
        program
    in
    if standalone then Generate.add_start_function ~context toplevel_name;
    let ch = open_out_bin file in
    Generate.wasm_output ch ~opt_source_map_file ~context;
    close_out ch;
    if debug_wat ()
    then (
      let ch = open_out_bin wat_file in
      Generate.output ch ~context;
      close_out ch);
    if times () then Format.eprintf "compilation: %a@." Timer.print t;
    generated_js, shapes
  in
  (if runtime_only
   then (
     Fs.gen_file output_file
     @@ fun tmp_output_file ->
     Fs.with_intermediate_file (Filename.temp_file "wasm" ".wasm")
     @@ fun tmp_wasm_file ->
     link_runtime ~profile runtime_wasm_files tmp_wasm_file;
     let primitives =
       tmp_wasm_file
       |> (fun file -> Link.Wasm_binary.read_imports ~file)
       |> List.filter_map ~f:(fun { Link.Wasm_binary.module_; name; _ } ->
           if String.equal module_ "js" then Some name else None)
       |> StringSet.of_list
     in
     let js_runtime, js_runtime_module = build_js_runtime ~primitives () in
     let z = Zip.open_out tmp_output_file in
     Zip.add_file z ~name:"runtime.wasm" ~file:tmp_wasm_file;
     Zip.add_entry z ~name:"runtime.js" ~contents:js_runtime;
     Option.iter js_runtime_module ~f:(fun contents ->
         Zip.add_entry z ~name:"runtime-module.js" ~contents);
     let prelude_uinfo = build_prelude z in
     Link.add_info
       z
       ~build_info:(Build_info.create `Runtime)
       ~unit_data:
         [ { Link.unit_name = "prelude"; unit_info = prelude_uinfo; fragments = [] } ]
       ();
     Zip.close_out z)
   else
     let kind, ic, close_ic, include_dirs =
       let input_file =
         match input_file with
         | None -> assert false
         | Some f -> f
       in
       let ch = open_in_bin input_file in
       let res = Parse_bytecode.from_channel ch in
       let include_dirs = Filename.dirname input_file :: include_dirs in
       res, ch, (fun () -> close_in ch), include_dirs
     in
     let include_cmis = toplevel && not no_cmis in
     let compile_cmo cmo cont =
       let t1 = Timer.make () in
       let code =
         Parse_bytecode.from_cmo
           ~includes:include_dirs
           ~include_cmis
           ~debug:need_debug
           cmo
           ic
       in
       let cmi_files =
         if include_cmis
         then
           let paths =
             include_dirs
             @ StringSet.elements (Parse_bytecode.Debug.paths code.debug ~units:code.cmis)
           in
           Pseudo_fs.collect_cmis ~cmis:code.cmis ~paths
         else []
       in
       let unit_info = Unit_info.of_cmo cmo in
       let (Global_name.Compunit unit_name) = Ocaml_compiler.Cmo_format.name cmo in
       if times () then Format.eprintf "  parsing: %a (%s)@." Timer.print t1 unit_name;
       Fs.with_intermediate_file (Filename.temp_file unit_name ".wasm")
       @@ fun tmp_wasm_file ->
       opt_with
         Fs.with_intermediate_file
         (if enable_source_maps
          then Some (Filename.temp_file unit_name ".wasm.map")
          else None)
       @@ fun opt_tmp_map_file ->
       let output ~file ~opt_source_map_file =
         output
           code
           ~wat_file:(Filename.concat (Filename.dirname output_file) (unit_name ^ ".wat"))
           ~unit_name:(Some unit_name)
           ~file
           ~opt_source_map_file
       in
       Binaryen.warn_if_unavailable profile;
       let fragments, shapes =
         if not (Binaryen.optimizes profile)
         then
           (* No wasm-opt: write the final file directly *)
           output ~file:tmp_wasm_file ~opt_source_map_file:opt_tmp_map_file
         else
           Fs.with_intermediate_file (Filename.temp_file unit_name ".wasm")
           @@ fun input_file ->
           opt_with
             Fs.with_intermediate_file
             (if enable_source_maps
              then Some (Filename.temp_file unit_name ".wasm.map")
              else None)
           @@ fun opt_input_sourcemap ->
           let res = output ~file:input_file ~opt_source_map_file:opt_input_sourcemap in
           Binaryen.optimize
             ~profile
             ~opt_input_sourcemap
             ~opt_output_sourcemap:opt_tmp_map_file
             ~input_file
             ~output_file:tmp_wasm_file
             ();
           res
       in
       let unit_data = { Link.unit_name; unit_info; fragments } in
       cont unit_data unit_name tmp_wasm_file opt_tmp_map_file shapes cmi_files
     in
     (match kind with
     | `Exe ->
         let t1 = Timer.make () in
         let dynlink = toplevel || dynlink in
         let code =
           Parse_bytecode.from_exe
             ~includes:include_dirs
             ~include_cmis
             ?exported_unit
             ~link_info:(toplevel || dynlink)
             ~linkall:dynlink
             ~debug:need_debug
             ic
         in
         if times () then Format.eprintf "  parsing: %a@." Timer.print t1;
         let embedded_files =
           let cmi_files =
             if include_cmis
             then
               let paths =
                 include_dirs
                 @ StringSet.elements
                     (Parse_bytecode.Debug.paths code.debug ~units:code.cmis)
               in
               Pseudo_fs.collect_cmis ~cmis:code.cmis ~paths
             else []
           in
           let user_files =
             List.concat_map fs_files ~f:(fun f ->
                 List.map
                   (Pseudo_fs.list_files f include_dirs)
                   ~f:(fun (name, filename) -> name, Fs.read_file filename))
           in
           user_files @ cmi_files
         in
         Fs.with_intermediate_file (Filename.temp_file "code" ".wasm")
         @@ fun input_wasm_file ->
         let dir = Filename.chop_extension output_file ^ ".assets" in
         Link.gen_dir dir
         @@ fun tmp_dir ->
         Sys.mkdir tmp_dir 0o777;
         let opt_sourcemap =
           if enable_source_maps
           then Some (Filename.concat tmp_dir "code.wasm.map")
           else None
         in
         let opt_source_map_file =
           if enable_source_maps
           then Some (Filename.temp_file "code" ".wasm.map")
           else None
         in
         let generated_js, _shapes =
           output
             code
             ~unit_name:None
             ~wat_file:(Filename.chop_extension output_file ^ ".wat")
             ~file:input_wasm_file
             ~opt_source_map_file
         in
         let tmp_wasm_file = Filename.concat tmp_dir "code.wasm" in
         let t2 = Timer.make ~get_time:Unix.time () in
         let primitives =
           link_and_optimize
             ~profile
             ~sourcemap_root
             ~sourcemap_don't_inline_content
             ~opt_sourcemap
             ~dynlink
             runtime_wasm_files
             [ input_wasm_file, opt_source_map_file ]
             tmp_wasm_file
         in
         if binaryen_times ()
         then Format.eprintf " link_and_optimize: %a@." Timer.print t2;
         let wasm_name =
           if Config.Flag.wasi ()
           then "code"
           else
             Printf.sprintf
               "code-%s"
               (String.sub (Digest.to_hex (Digest.file tmp_wasm_file)) ~pos:0 ~len:20)
         in
         let tmp_wasm_file' = Filename.concat tmp_dir (wasm_name ^ ".wasm") in
         Sys.rename tmp_wasm_file tmp_wasm_file';
         if enable_source_maps
         then (
           Sys.rename (Filename.concat tmp_dir "code.wasm.map") (tmp_wasm_file' ^ ".map");
           Link.Wasm_binary.append_source_map_section
             ~file:tmp_wasm_file'
             ~url:(wasm_name ^ ".wasm.map"));
         if times () then Format.eprintf "Start building js runtime@.";
         let js_runtime, _ =
           let missing_primitives =
             let l = Link.Wasm_binary.read_imports ~file:tmp_wasm_file' in
             List.filter_map
               ~f:(fun { Link.Wasm_binary.module_; name; _ } ->
                 if String.equal module_ "env" then Some name else None)
               l
           in
           build_js_runtime
             ~primitives
             ~esm
             ~runtime_arguments:
               (Link.build_runtime_arguments
                  ~esm
                  ~missing_primitives
                  ~wasm_dir:dir
                  ~link_spec:[ wasm_name, None ]
                  ~separate_compilation:false
                  ~generated_js:[ None, generated_js ]
                  ~embedded_files
                  ())
             ()
         in
         Fs.gen_file output_file
         @@ fun tmp_output_file ->
         Fs.write_file ~name:tmp_output_file ~contents:js_runtime
     | `Cmo cmo ->
         Fs.gen_file output_file
         @@ fun tmp_output_file ->
         let z = Zip.open_out tmp_output_file in
         let compile_cmo' z cmo =
           compile_cmo
             cmo
             (fun unit_data unit_name tmp_wasm_file opt_tmp_map_file shapes cmi_files ->
               Zip.add_file z ~name:"code.wasm" ~file:tmp_wasm_file;
               Zip.add_entry z ~name:"link_order" ~contents:unit_name;
               Zip.add_entry z ~name:"shapes.sexp" ~contents:(string_of_shapes shapes);
               add_source_map sourcemap_don't_inline_content z (`File opt_tmp_map_file);
               if not (List.is_empty cmi_files)
               then
                 Zip.add_entry
                   z
                   ~name:"embedded_files"
                   ~contents:(Marshal.to_string cmi_files []);
               unit_data)
         in
         let unit_data = [ compile_cmo' z cmo ] in
         Link.add_info z ~build_info:(Build_info.create `Cmo) ~unit_data ();
         Zip.close_out z
     | `Cma cma ->
         Fs.gen_file output_file
         @@ fun tmp_output_file ->
         let z = Zip.open_out tmp_output_file in
         let unit_data =
           let tmp_buf = Buffer.create 10000 in
           List.fold_right
             ~f:(fun cmo cont l ->
               compile_cmo cmo
               @@ fun unit_data
                      unit_name
                      tmp_wasm_file
                      opt_tmp_map_file
                      shapes
                      cmi_files
                    ->
               cont
                 (( unit_data
                  , unit_name
                  , tmp_wasm_file
                  , opt_tmp_map_file
                  , shapes
                  , cmi_files )
                 :: l))
             cma.lib_units
             ~init:(fun l ->
               Fs.with_intermediate_file (Filename.temp_file "wasm" ".wasm")
               @@ fun tmp_wasm_file ->
               let l = List.rev l in
               let { Wasm_link.source_map; _ } =
                 Wasm_link.f
                   (List.map
                      ~f:(fun (_, _, file, opt_source_map, _, _) ->
                        { Wasm_link.module_name = "OCaml"
                        ; file
                        ; code = None
                        ; opt_source_map =
                            Option.map
                              ~f:(fun f -> Source_map.Standard.of_file ~tmp_buf f)
                              opt_source_map
                        })
                      l)
                   ~output_file:tmp_wasm_file
               in
               Zip.add_file z ~name:"code.wasm" ~file:tmp_wasm_file;
               Zip.add_entry
                 z
                 ~name:"link_order"
                 ~contents:
                   (String.concat
                      ~sep:"\x00"
                      (List.map ~f:(fun (_, unit_name, _, _, _, _) -> unit_name) l));
               let shapes =
                 List.fold_left
                   ~init:StringMap.empty
                   ~f:(fun acc (_, _, _, _, shapes, _) -> merge_shape acc shapes)
                   l
               in
               Zip.add_entry z ~name:"shapes.sexp" ~contents:(string_of_shapes shapes);
               if enable_source_maps
               then
                 add_source_map sourcemap_don't_inline_content z (`Source_map source_map);
               let cmi_files = List.concat_map ~f:(fun (_, _, _, _, _, cmis) -> cmis) l in
               if not (List.is_empty cmi_files)
               then
                 Zip.add_entry
                   z
                   ~name:"embedded_files"
                   ~contents:(Marshal.to_string cmi_files []);
               List.map ~f:(fun (unit_data, _, _, _, _, _) -> unit_data) l)
             []
         in
         Link.add_info z ~build_info:(Build_info.create `Cma) ~unit_data ();
         Zip.close_out z);
     close_ic ());
  Debug.stop_profiling ()

let info name =
  Info.make
    ~name
    ~doc:"Wasm_of_ocaml compiler"
    ~description:"Wasm_of_ocaml is a compiler from OCaml bytecode to WebAssembly."

let options = Cmd_arg.options ()

let term = Cmdliner.Term.(const run $ options)

let command =
  let t = Cmdliner.Term.(const run $ options) in
  Cmdliner.Cmd.v (info "compile") t
