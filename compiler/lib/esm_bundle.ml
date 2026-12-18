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

open! Stdlib
open Javascript

(* Build a substitution map from import identifiers to their resolved source identifiers.
   This allows us to directly replace uses of import bindings with the actual source
   variables, avoiding intermediate const bindings. *)
let build_import_substitutions
    (m : Esm.esm_module)
    (all_modules : Esm.esm_module Esm.ModuleId.Map.t) : ident Code.Var.Map.t =
  List.fold_left m.imports ~init:Code.Var.Map.empty ~f:(fun acc import ->
      let source_module =
        match Esm.ModuleId.Map.find_opt import.Esm.source all_modules with
        | Some m -> m
        | None -> failwith ("Module not found: " ^ Esm.ModuleId.to_path import.Esm.source)
      in
      List.fold_left import.Esm.bindings ~init:acc ~f:(fun acc binding ->
          match binding with
          | Esm.ImportSideEffect -> acc
          | Esm.ImportDefault local_id -> (
              let export =
                match StringMap.find_opt "default" source_module.exports with
                | Some e -> e
                | None ->
                    failwith
                      ("No default export in " ^ Esm.ModuleId.to_path import.Esm.source)
              in
              let source_ident = Esm.resolve_reexport all_modules export in
              match local_id with
              | V v -> Code.Var.Map.add v source_ident acc
              | S _ -> acc)
          | Esm.ImportNamed (orig_name, local_id) -> (
              let export =
                match StringMap.find_opt orig_name source_module.exports with
                | Some e -> e
                | None ->
                    failwith
                      (Printf.sprintf
                         "No export '%s' in %s"
                         orig_name
                         (Esm.ModuleId.to_path import.Esm.source))
              in
              let source_ident = Esm.resolve_reexport all_modules export in
              match local_id with
              | V v -> Code.Var.Map.add v source_ident acc
              | S _ -> acc)
          | Esm.ImportNamespace _ ->
              (* Namespace imports still need object creation, handled separately *)
              acc))

(* ========== Namespace Import Optimization ========== *)

(* Analyze namespace usage to find which fields are accessed.
   Returns None if the namespace is used in a way that prevents optimization
   (e.g., passed to a function, used as a value itself).
   Returns Some field_set if only static field accesses are found. *)

type namespace_usage =
  | Only_fields of StringSet.t (* Only static field accesses *)
  | Cannot_optimize (* Namespace used in non-field-access way *)

class collect_namespace_accesses (namespace_vars : Code.Var.Set.t) =
  object (self)
    inherit Js_traverse.iter as super

    val mutable usage : namespace_usage Code.Var.Map.t = Code.Var.Map.empty

    method get_usage = usage

    method private mark_cannot_optimize v =
      usage <- Code.Var.Map.add v Cannot_optimize usage

    method private add_field_access v field =
      let current =
        match Code.Var.Map.find_opt v usage with
        | None -> Only_fields StringSet.empty
        | Some x -> x
      in
      match current with
      | Cannot_optimize -> ()
      | Only_fields fields ->
          usage <- Code.Var.Map.add v (Only_fields (StringSet.add field fields)) usage

    method! expression e =
      match e with
      (* ns.field - static field access via dot notation *)
      | EDot (EVar (V v), _, Utf8 field) when Code.Var.Set.mem v namespace_vars ->
          self#add_field_access v field
      (* ns["field"] - static field access via bracket notation with string literal *)
      | EAccess (EVar (V v), _, EStr (Utf8 field)) when Code.Var.Set.mem v namespace_vars
        -> self#add_field_access v field
      (* ns[expr] - dynamic access, cannot optimize *)
      | EAccess (EVar (V v), _, idx) when Code.Var.Set.mem v namespace_vars ->
          self#mark_cannot_optimize v;
          (* The index can itself use a namespace *)
          self#expression idx
      (* EVar ns - namespace used as a value (not a field access) *)
      | EVar (V v) when Code.Var.Set.mem v namespace_vars -> self#mark_cannot_optimize v
      | _ -> super#expression e
  end

(* Transform namespace imports into named imports based on field usage analysis.
   Returns updated module with transformed imports and body. Accessing a field
   that the imported module does not export evaluates to [undefined]. *)
let optimize_namespace_imports
    ~(modules : Esm.esm_module Esm.ModuleId.Map.t)
    (m : Esm.esm_module) : Esm.esm_module =
  (* Collect all namespace import identifiers *)
  let namespace_vars =
    List.fold_left m.imports ~init:Code.Var.Map.empty ~f:(fun acc import ->
        List.fold_left import.Esm.bindings ~init:acc ~f:(fun acc binding ->
            match binding with
            | Esm.ImportNamespace (V v) -> Code.Var.Map.add v import.Esm.source acc
            | Esm.ImportNamespace (S _)
            | Esm.ImportNamed _ | Esm.ImportDefault _ | Esm.ImportSideEffect -> acc))
  in
  if Code.Var.Map.is_empty namespace_vars
  then m
  else
    let namespace_var_set =
      Code.Var.Map.fold
        (fun v _ acc -> Code.Var.Set.add v acc)
        namespace_vars
        Code.Var.Set.empty
    in
    (* Analyze field accesses *)
    let collector = new collect_namespace_accesses namespace_var_set in
    collector#program m.body;
    let usage = collector#get_usage in
    (* A namespace that is itself exported is used as a value by the export
       statement (which is not part of [m.body]): it cannot be optimized. *)
    let exported_vars =
      StringMap.fold
        (fun _ (e : Esm.export_entry) acc ->
          match e.local_ident with
          | V v -> Code.Var.Set.add v acc
          | S _ -> acc)
        m.exports
        Code.Var.Set.empty
    in
    (* Build a map from (namespace_var, field) -> fresh_ident for optimizable
       namespaces. A field that the source module does not export is mapped
       to [None]. *)
    let field_idents : ident option StringMap.t Code.Var.Map.t =
      Code.Var.Map.fold
        (fun v source acc ->
          match
            Code.Var.Map.find_opt v usage, Esm.ModuleId.Map.find_opt source modules
          with
          | Some (Only_fields _), _ when Code.Var.Set.mem v exported_vars -> acc
          | Some (Only_fields fields), Some source_module ->
              let field_map =
                StringSet.fold
                  (fun field fmap ->
                    let id =
                      if StringMap.mem field source_module.Esm.exports
                      then Some (V (Code.Var.fresh_n field))
                      else None
                    in
                    StringMap.add field id fmap)
                  fields
                  StringMap.empty
              in
              Code.Var.Map.add v field_map acc
          | Some (Only_fields _), None | Some Cannot_optimize, _ | None, _ -> acc)
        namespace_vars
        Code.Var.Map.empty
    in
    (* Transform imports: replace optimizable ImportNamespace with ImportNamed *)
    let imports =
      List.map m.imports ~f:(fun import ->
          let bindings =
            List.concat_map import.Esm.bindings ~f:(fun binding ->
                match binding with
                | Esm.ImportNamespace (V v) -> (
                    match Code.Var.Map.find_opt v field_idents with
                    | Some field_map ->
                        (* Replace with named imports *)
                        StringMap.fold
                          (fun field local_id acc ->
                            match local_id with
                            | Some local_id -> Esm.ImportNamed (field, local_id) :: acc
                            | None -> acc)
                          field_map
                          []
                    | None ->
                        (* Keep as namespace import *)
                        [ binding ])
                | Esm.ImportNamespace (S _)
                | Esm.ImportNamed _ | Esm.ImportDefault _ | Esm.ImportSideEffect ->
                    [ binding ])
          in
          { import with bindings })
    in
    (* Transform body: replace ns.field with the fresh identifier *)
    let body =
      let undefined = EUn (Void, ENum (Num.of_targetint Targetint.zero)) in
      let replacer =
        object
          inherit Js_traverse.map as super

          method! expression e =
            match e with
            | EDot (EVar (V v), _, Utf8 field) -> (
                match Code.Var.Map.find_opt v field_idents with
                | Some field_map -> (
                    match StringMap.find_opt field field_map with
                    | Some (Some local_id) -> EVar local_id
                    | Some None -> undefined
                    | None -> super#expression e)
                | None -> super#expression e)
            | EAccess (EVar (V v), _, EStr (Utf8 field)) -> (
                match Code.Var.Map.find_opt v field_idents with
                | Some field_map -> (
                    match StringMap.find_opt field field_map with
                    | Some (Some local_id) -> EVar local_id
                    | Some None -> undefined
                    | None -> super#expression e)
                | None -> super#expression e)
            | _ -> super#expression e
        end
      in
      replacer#program m.body
    in
    { m with imports; body }

(* Build a namespace object: one getter per export, in the order of the
   export names. Getters make the properties live bindings, and they allow
   creating the object before the exported bindings are initialized. *)
let namespace_object (exports : (string * ident) list) : expression =
  EObj
    (List.map exports ~f:(fun (name, source_ident) ->
         let name_utf8 = Utf8_string.of_string_exn name in
         let pn = if is_ident name then PNI name_utf8 else PNS name_utf8 in
         PropertyMethod
           ( pn
           , MethodGet
               ( { async = false; generator = false }
               , list []
               , [ Return_statement (Some (EVar source_ident), N), N ]
               , N ) )))

(* Generate bindings only for namespace imports, which require object creation *)
let generate_namespace_bindings
    (m : Esm.esm_module)
    (all_modules : Esm.esm_module Esm.ModuleId.Map.t) : statement_list =
  List.concat_map m.imports ~f:(fun import ->
      let source_module =
        match Esm.ModuleId.Map.find_opt import.Esm.source all_modules with
        | Some m -> m
        | None -> failwith ("Module not found: " ^ Esm.ModuleId.to_path import.Esm.source)
      in
      List.filter_map import.Esm.bindings ~f:(fun binding ->
          match binding with
          | Esm.ImportNamespace local_id ->
              (* Create object with all exports *)
              let exports =
                List.map
                  (StringMap.bindings source_module.exports)
                  ~f:(fun (name, export) -> name, Esm.resolve_reexport all_modules export)
              in
              Some
                ( Variable_statement
                    (Const, [ DeclIdent (local_id, Some (namespace_object exports, N)) ])
                , N )
          | Esm.ImportNamed _ | Esm.ImportDefault _ | Esm.ImportSideEffect -> None))

(* Substitution traversal: replace import identifiers with their source identifiers *)
class substitute_imports (subst : ident Code.Var.Map.t) =
  object
    inherit Js_traverse.map

    method! ident i =
      match i with
      | V v -> (
          match Code.Var.Map.find_opt v subst with
          | Some target -> target
          | None -> i)
      | S _ -> i
  end

let apply_import_substitutions subst stmts =
  if Code.Var.Map.is_empty subst
  then stmts
  else (new substitute_imports subst)#program stmts

let bundle (graph : Esm.module_graph) ~(entry_points : Esm.ModuleId.t list) : program =
  let sorted = Esm.evaluation_order graph ~roots:entry_points in
  let stmts =
    List.map sorted ~f:(fun id ->
        match Esm.ModuleId.Map.find_opt id graph.modules with
        | None -> [], []
        | Some m ->
            (* Optimize namespace imports: convert `ns.field` to named imports *)
            let m = optimize_namespace_imports ~modules:graph.modules m in
            (* Build substitution map and apply to body *)
            let subst = build_import_substitutions m graph.modules in
            let body = apply_import_substitutions subst m.body in
            (* Generate namespace bindings (only for non-optimized namespaces) *)
            let namespace_stmts = generate_namespace_bindings m graph.modules in
            namespace_stmts, body)
  in
  (* Namespace objects exist before any module is evaluated: with an import
     cycle, a module can be used before the modules importing it have been
     evaluated. So, they are all created first. *)
  let namespace_stmts = List.concat_map stmts ~f:fst in
  let body_stmts = List.concat_map stmts ~f:snd in
  (* Generate export statements for entry point modules. Exporting a name
     twice is a syntax error: several entry points can export the same
     binding under the same name, but not different ones. *)
  let export_stmts =
    let seen = ref StringMap.empty in
    List.concat_map entry_points ~f:(fun entry_id ->
        match Esm.ModuleId.Map.find_opt entry_id graph.modules with
        | None -> []
        | Some m ->
            StringMap.fold
              (fun _export_name export acc ->
                (* Get the source identifier - resolve re-exports *)
                let source_ident = Esm.resolve_reexport graph.modules export in
                match StringMap.find_opt export.exported_name !seen with
                | Some (ident, _) when ident_equal ident source_ident -> acc
                | Some (_, other_id) ->
                    failwith
                      (Printf.sprintf
                         "Conflicting export '%s' in entry points %s and %s"
                         export.exported_name
                         (Esm.ModuleId.to_path other_id)
                         (Esm.ModuleId.to_path entry_id))
                | None ->
                    seen :=
                      StringMap.add export.exported_name (source_ident, entry_id) !seen;
                    let exported_name = Utf8_string.of_string_exn export.exported_name in
                    ( Export (ExportNames [ source_ident, exported_name ], Parse_info.zero)
                    , N )
                    :: acc)
              m.exports
              [])
  in
  namespace_stmts @ body_stmts @ export_stmts

(* ========== Convenience Function ========== *)

let bundle_modules ~parse ~resolve ~entry_points ~tree_shake:do_tree_shake : program =
  let graph = Esm.build_graph ~parse ~resolve ~entry_points in
  let entry_ids = List.map entry_points ~f:Esm.ModuleId.of_path in
  let graph =
    if do_tree_shake
    then
      (* Optimize namespace imports before shaking: a namespace import keeps
         every export of the imported module alive, while the named imports
         it optimizes into only keep the fields actually accessed. *)
      let graph =
        { graph with
          modules =
            Esm.ModuleId.Map.map
              (optimize_namespace_imports ~modules:graph.modules)
              graph.modules
        }
      in
      let entry_exports =
        List.fold_left entry_ids ~init:Esm.ModuleId.Map.empty ~f:(fun acc id ->
            Esm.ModuleId.Map.add id StringSet.empty acc)
      in
      Esm_tree_shake.run graph ~entry_exports
    else graph
  in
  bundle graph ~entry_points:entry_ids

(* ========== Module Merging ========== *)

(* Convert an Esm.import_entry back to a Javascript.Import statement *)
let generate_import_statement (import : Esm.import_entry) : statement =
  let from = Utf8_string.of_string_exn (Esm.ModuleId.to_path import.Esm.source) in
  (* Collect bindings by type *)
  let default_opt, named, namespace_opt, has_side_effect =
    List.fold_left
      import.Esm.bindings
      ~init:(None, [], None, false)
      ~f:(fun (def, named, ns, side) binding ->
        match binding with
        | Esm.ImportDefault id -> Some id, named, ns, side
        | Esm.ImportNamed (orig_name, local_id) ->
            def, (Utf8_string.of_string_exn orig_name, local_id) :: named, ns, side
        | Esm.ImportNamespace id -> def, named, Some id, side
        | Esm.ImportSideEffect -> def, named, ns, true)
  in
  let kind =
    match default_opt, List.rev named, namespace_opt, has_side_effect with
    | None, [], None, true -> SideEffect
    | Some id, [], None, _ -> Default id
    | def_opt, named, None, _ when not (List.is_empty named) -> Named (def_opt, named)
    | def_opt, [], Some ns_id, _ -> Namespace (def_opt, ns_id)
    | _ -> SideEffect (* fallback *)
  in
  Import ({ from; kind; withClause = None }, Parse_info.zero)

let merge_modules ~dest (modules : Esm.esm_module list) : program =
  let dest_id = Esm.ModuleId.of_path dest in
  (* Build a combined map of all exports across all modules.
     When an import from dest is found, we look up the export by name here. *)
  let all_exports =
    List.fold_left modules ~init:StringMap.empty ~f:(fun acc m ->
        StringMap.fold
          (fun name export acc ->
            (* First module's export wins for conflicting names *)
            if StringMap.mem name acc then acc else StringMap.add name export acc)
          m.Esm.exports
          acc)
  in
  (* Resolve a name exported by the merged module to the binding it denotes,
     following re-exports from [dest] itself. *)
  let rec resolve_export ~visited name =
    match StringMap.find_opt name all_exports with
    | None -> failwith (Printf.sprintf "No export '%s' in %s" name dest)
    | Some export -> (
        match export.Esm.kind with
        | Esm.Export_reexport (source, orig) when Esm.ModuleId.equal source dest_id ->
            if StringSet.mem name visited
            then failwith (Printf.sprintf "Cyclic re-export of '%s' in %s" name dest)
            else resolve_export ~visited:(StringSet.add name visited) orig
        | Esm.Export_reexport (source, orig) -> `External (source, orig)
        | Esm.Export_var | Esm.Export_fun | Esm.Export_class ->
            `Local export.Esm.local_ident)
  in
  let resolve_export name = resolve_export ~visited:StringSet.empty name in
  (* Collect external imports (not from dest) and generate import statements *)
  let import_stmts =
    List.concat_map modules ~f:(fun m ->
        List.filter_map m.Esm.imports ~f:(fun import ->
            if Esm.ModuleId.equal import.Esm.source dest_id
            then None (* Internal import - will be substituted *)
            else Some (generate_import_statement import, N)))
  in
  (* Statements binding the imports from [dest] that cannot be replaced by a
     binding of the merged module: imports of a name that [dest] re-exports
     from another module, and namespace objects. *)
  let internal_import_stmts = ref [] in
  let add_internal_import_stmt stmt =
    internal_import_stmts := (stmt, N) :: !internal_import_stmts
  in
  let import_from source orig local_id =
    add_internal_import_stmt
      (generate_import_statement
         { Esm.source; bindings = [ Esm.ImportNamed (orig, local_id) ] })
  in
  (* Process each module: filter imports and build substitutions *)
  let processed =
    List.map modules ~f:(fun m ->
        (* Filter out imports from the destination module *)
        let internal_imports =
          List.filter m.Esm.imports ~f:(fun import ->
              Esm.ModuleId.equal import.Esm.source dest_id)
        in
        (* Build substitution for internal imports *)
        let subst =
          List.fold_left internal_imports ~init:Code.Var.Map.empty ~f:(fun acc import ->
              let import_named acc orig_name local_id =
                match resolve_export orig_name, local_id with
                | `Local target, V v -> Code.Var.Map.add v target acc
                | `Local _, S _ -> acc
                | `External (source, orig), _ ->
                    import_from source orig local_id;
                    acc
              in
              List.fold_left import.Esm.bindings ~init:acc ~f:(fun acc binding ->
                  match binding with
                  | Esm.ImportNamed (orig_name, local_id) ->
                      import_named acc orig_name local_id
                  | Esm.ImportDefault local_id -> import_named acc "default" local_id
                  | Esm.ImportNamespace local_id ->
                      let exports =
                        List.map (StringMap.bindings all_exports) ~f:(fun (name, _) ->
                            match resolve_export name with
                            | `Local target -> name, target
                            | `External (source, orig) ->
                                let id = V (Code.Var.fresh_n name) in
                                import_from source orig id;
                                name, id)
                      in
                      add_internal_import_stmt
                        (Variable_statement
                           ( Const
                           , [ DeclIdent (local_id, Some (namespace_object exports, N)) ]
                           ));
                      acc
                  | Esm.ImportSideEffect -> acc))
        in
        m, subst)
  in
  let internal_import_stmts =
    (* Imports first, then namespace objects *)
    let imports, others =
      List.partition (List.rev !internal_import_stmts) ~f:(fun (stmt, _) ->
          match stmt with
          | Import _ -> true
          | _ -> false)
    in
    imports @ others
  in
  let body_stmts =
    List.concat_map processed ~f:(fun (m, subst) ->
        apply_import_substitutions subst m.Esm.body)
  in
  (* Collect exports from all modules. Duplicate export names across modules
     would be a JavaScript syntax error: keep the first one, consistent with
     the "first wins" rule used for import resolution. A re-export from
     [dest] denotes a binding of the merged module; a re-export from another
     module is kept as such. *)
  let export_stmts =
    let seen = ref StringSet.empty in
    let export_from source orig exported_name =
      ExportFrom
        { kind = Export_names [ Utf8_string.of_string_exn orig, exported_name ]
        ; from = Utf8_string.of_string_exn (Esm.ModuleId.to_path source)
        ; withClause = None
        }
    in
    List.concat_map processed ~f:(fun (m, subst) ->
        StringMap.fold
          (fun name export acc ->
            if StringSet.mem name !seen
            then acc
            else begin
              seen := StringSet.add name !seen;
              let exported_name = Utf8_string.of_string_exn export.Esm.exported_name in
              let export_stmt =
                match resolve_export name with
                | `External (source, orig) -> export_from source orig exported_name
                | `Local local_ident ->
                    let local_ident =
                      match local_ident with
                      | V v -> (
                          match Code.Var.Map.find_opt v subst with
                          | Some target -> target
                          | None -> local_ident)
                      | S _ -> local_ident
                    in
                    ExportNames [ local_ident, exported_name ]
              in
              (Export (export_stmt, Parse_info.zero), N) :: acc
            end)
          m.Esm.exports
          [])
  in
  (* [export * from] another module is kept; from [dest], it is redundant *)
  let star_export_stmts =
    let seen = ref Esm.ModuleId.Set.empty in
    List.concat_map modules ~f:(fun m ->
        List.filter_map m.Esm.star_exports ~f:(fun source ->
            if Esm.ModuleId.equal source dest_id || Esm.ModuleId.Set.mem source !seen
            then None
            else begin
              seen := Esm.ModuleId.Set.add source !seen;
              Some
                ( Export
                    ( ExportFrom
                        { kind = Export_all None
                        ; from = Utf8_string.of_string_exn (Esm.ModuleId.to_path source)
                        ; withClause = None
                        }
                    , Parse_info.zero )
                , N )
            end))
  in
  import_stmts @ internal_import_stmts @ body_stmts @ export_stmts @ star_export_stmts
