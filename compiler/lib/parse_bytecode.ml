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

open! Stdlib
open Code
open Instr

let debug_parser = Debug.find "parser"

let debug_sourcemap = Debug.find "sourcemap"

let times = Debug.find "times"

(* The Wasm code generator names the counter of a conversion site after the
   enclosing function and its location *)
let count_conversion_sites = Debug.find ~even_if_quiet:true "count-conversion-sites"

type bytecode = string

let predefined_exceptions =
  Runtimedef.builtin_exceptions |> Array.to_list |> List.mapi ~f:(fun i name -> i, name)

(* Read and manipulate debug section *)
module Debug : sig
  type t

  type position =
    | Before
    | After

  val names : t -> bool

  val enabled : t -> bool

  val dbg_section_needed : t -> bool

  type modules

  type kind =
    | Kind_before
    | Kind_after
    | Kind_pseudo

  type info =
    | Info_function
    | Info_return
    | Info_other
    | Info_unyielding_call

  type rec_env

  (* What we keep of a debug event *)
  type event = private
    { names : Ident.t array
    ; rec_env : rec_env
    ; modules : modules
    ; source : string option
    ; loc : Location.t
    ; kind : kind
    ; info : info
    }

  val no_ident : Ident.t

  val find : t -> Code.Addr.t -> Ident.t array * modules

  val is_module : modules -> Ident.t -> bool

  val find_rec : t -> Code.Addr.t -> (int * Ident.t) list

  val find_loc : t -> position:position -> Code.Addr.t -> Parse_info.t option

  val find_locs : t -> int -> event list

  val call_yielding_kind :
    t -> call:[ `Tail | `Non_tail ] -> pc:Code.Addr.t -> nargs:int -> yielding_kind
  (** Whether the debug events contain an [Event_unyielding_call nargs] event
      for the call at [pc], i.e. the OCaml compiler has proven that the call
      cannot perform an effect. For a non-tail call ([call = `Non_tail]), the
      event is located at the return address (the pc following the apply
      instruction); for a tail call ([call = `Tail]), at the pc of the appterm
      instruction itself. Since a return address is the pc of the following
      instruction -- which can itself be a call -- the event must correspond to
      the right kind of call, and its number of arguments must match, for the
      information to apply. Returns [May_yield] unless the current
      configuration makes use of this information (see
      [Config.Flag.oxcaml_use_unyielding_debuginfo_for_effect_cps]). *)

  val event_location : position:position -> event -> Parse_info.t

  val read_unit_events :
       paths:string list
    -> crcs:string option String.Hashtbl.t
    -> orig:int
    -> t
    -> Instruct.debug_event list
    -> unit

  val read :
       t
    -> crcs:Ocaml_compiler.Import_info.t list
    -> includes:string list
    -> in_channel
    -> unit

  val read_event_list :
       t
    -> crcs:Ocaml_compiler.Import_info.t list
    -> includes:string list
    -> orig:int
    -> in_channel
    -> unit

  val create : include_cmis:bool -> bool -> t

  type summary

  val summarize : t -> summary

  val default_summary : summary

  val is_empty : summary -> bool

  val paths : summary -> units:StringSet.t -> StringSet.t
end = struct
  open Instruct

  type path = string

  type ml_unit =
    { module_name : string
    ; crc : string option
    ; paths : string list
    ; source : path option
    }
  [@@ocaml.warning "-unused-field"]

  (* Whether the capitalized identifiers bound on the stack are modules.
     There is one table per compilation unit: the stamp of an identifier
     is only unique within its unit. *)
  type modules = bool Ident.Tbl.t

  type kind =
    | Kind_before
    | Kind_after
    | Kind_pseudo

  type info =
    | Info_function
    | Info_return
    | Info_other
    | Info_unyielding_call

  (* The part of the compilation environment where the functions of a
     recursive definition are bound. We keep the value read from the
     bytecode file, which shares a lot between events. *)
  module Rec_env = struct
    type t = int Ident.tbl

    let get (env : compilation_env) : t = env.ce_rec
  end
  [@@if
    ocaml_version < (4, 14, 3) || (ocaml_version >= (5, 0) && ocaml_version < (5, 2, 0))]

  module Rec_env = struct
    type t = closure_env

    let get (env : compilation_env) : t = env.ce_closure
  end
  [@@if
    not
      (ocaml_version < (4, 14, 3)
      || (ocaml_version >= (5, 0) && ocaml_version < (5, 2, 0)))]

  type rec_env = Rec_env.t

  (* What we keep of a debug event. The events are large once
     unmarshalled, and there are many of them: we only retain the
     pieces of information we use. *)
  type event =
    { names : Ident.t array
          (* The identifier bound to each stack slot, indexed from the
             top of the stack *)
    ; rec_env : rec_env
    ; modules : modules
    ; source : path option
    ; loc : Location.t (* [Location.none] when locations are not needed *)
    ; kind : kind
    ; info : info
    }

  (* Marks the stack slots which are not bound to an identifier *)
  let no_ident = Ident.create_local "*none*"

  (* Consecutive events often have the same stack: in this case, we
     share their arrays of names. *)
  type last_names =
    { mutable last_stack : int Ident.tbl
    ; mutable last_stacksize : int
    ; mutable last_slots : Ident.t array
    }

  module UnitTable = Hashtbl.Make (struct
    type t = string * string option

    let hash = Hashtbl.hash

    let equal (a, b) (c, d) = String.equal a c && Option.equal String.equal b d
  end)

  type t =
    { events_by_pc : event Int.Hashtbl.t
    ; units : ml_unit UnitTable.t
    ; names : bool
    ; enabled : bool
    ; closure_locations : bool
    ; include_cmis : bool
    ; unyielding_info : bool
          (* Whether unyielding-call events should be collected and used (see
             [call_yielding_kind]) *)
    ; unyielding_calls : ([ `Tail | `Non_tail ] * int) Int.Hashtbl.t
          (* pc -> (kind of call, number of arguments) *)
    }

  type position =
    | Before
    | After

  let names t = t.names

  let enabled t = t.enabled

  let dbg_section_needed t = t.names || t.enabled || t.include_cmis || t.unyielding_info

  let relocate_event orig ev = ev.ev_pos <- (orig + ev.ev_pos) / 4

  let create ~include_cmis enabled =
    let names = enabled || Config.Flag.pretty () in
    let unyielding_info =
      (* This information allows emitting direct-style calls in CPS context
         (double translation), or keeping functions in direct style by
         running their CPS callees to completion (CPS translation), so it is
         only of use when the program is CPS-translated. *)
      Config.Flag.oxcaml_use_unyielding_debuginfo_for_effect_cps ()
      &&
      match Config.effects () with
      | `Double_translation | `Cps -> true
      | `Disabled | `Jspi | `Native -> false
    in
    { events_by_pc = Int.Hashtbl.create 17
    ; units = UnitTable.create 17
    ; names
    ; enabled
    ; closure_locations = enabled || count_conversion_sites ()
    ; include_cmis
    ; unyielding_info
    ; unyielding_calls = Int.Hashtbl.create 17
    }

  let find_ml_in_paths paths name =
    let uname = String.uncapitalize_ascii name in
    match Fs.find_in_path paths (uname ^ ".ml") with
    | Some _ as x -> x
    | None -> Fs.find_in_path paths (name ^ ".ml")

  let event_unyielding_call ev =
    match ev.ev_info with
    | Event_unyielding_call nargs ->
        (* Distinguish the pseudo markers placed at the instruction of a tail
           call from the events at the return address of a non-tail call: tail
           markers are pseudo events created with [Event_none], whereas a
           non-tail call's [Event_after] either keeps its kind or is weakened
           to a pseudo event with an [Event_parent] representation (see
           [Bytegen.weaken_event]). The return address of a call is the pc of
           the next instruction, which can itself be a call; requiring the
           kinds to match (in [call_yielding_kind]) prevents attributing an
           event to the wrong call. *)
        let call =
          match ev.ev_kind, ev.ev_repr with
          | Event_pseudo, Event_none -> `Tail
          | Event_pseudo, (Event_parent _ | Event_child _)
          | (Event_before | Event_after _), _
          | ((Event_after_untyped, _) [@if oxcaml]) -> `Non_tail
        in
        Some (call, nargs)
    | Event_function | Event_return _ | Event_other -> None
  [@@if oxcaml]

  let event_unyielding_call (_ : debug_event) = None [@@if not oxcaml]

  let read_event
      ~paths
      ~crcs
      ~orig
      ~modules
      ~last_names
      { events_by_pc
      ; units
      ; names
      ; enabled
      ; closure_locations
      ; include_cmis
      ; unyielding_info
      ; unyielding_calls
      }
      ev =
    relocate_event orig ev;
    (if unyielding_info
     then
       match event_unyielding_call ev with
       | Some info -> Int.Hashtbl.replace unyielding_calls ev.ev_pos info
       | None -> ());
    (* The unit table is also used to locate the [.cmi] files to embed when
       compiling a toplevel, so it must be filled even when no event is
       recorded. *)
    if enabled || names || include_cmis
    then
      let pos_fname =
        match ev.ev_loc.Location.loc_start.Lexing.pos_fname with
        | "_none_" -> None
        | x -> Some x
      in
      let ev_module = ev.ev_module in
      let unit =
        try UnitTable.find units (ev_module, pos_fname)
        with Not_found ->
          let crc = String.Hashtbl.find_opt crcs ev_module |> Option.join in
          let source : path option =
            (* First search the source based on [pos_fname] because the
               filename of the source might be unreleased to the
               module name. (e.g. pos_fname = list.ml, module = Stdlib__list) *)
            let from_pos_fname =
              match pos_fname with
              | None -> None
              | Some pos_fname -> (
                  match Fs.find_in_path paths pos_fname with
                  | Some _ as x -> x
                  | None -> Fs.find_in_path paths (Filename.basename pos_fname))
            in
            match from_pos_fname with
            | None -> find_ml_in_paths paths ev_module
            | Some _ as x -> x
          in
          let source =
            match source with
            | None -> None
            | Some source -> Some (Fs.absolute_path source)
          in
          if debug_sourcemap ()
          then
            Format.eprintf
              "module:%s - source:%s - name:%s\n%!"
              ev_module
              (match source with
              | None -> "NONE"
              | Some x -> x)
              (match pos_fname with
              | None -> "NONE"
              | Some x -> x);
          let u = { module_name = ev_module; crc; source; paths } in
          UnitTable.add units (ev_module, pos_fname) u;
          u
      in
      if enabled || names
      then (
        (* The typing environment is only used to tell which variables
           are bound to modules. It is by far the largest part of the
           debug information, so we resolve this now and drop it. *)
        Ident.iter
          (fun ident _ ->
            match (Ident.name ident).[0] with
            | 'A' .. 'Z' when not (Ident.Tbl.mem modules ident) -> (
                match Ocaml_compiler.is_module_in_summary ident ev.ev_typenv with
                | Module -> Ident.Tbl.add modules ident true
                | Not_module -> Ident.Tbl.add modules ident false
                | Unknown -> ())
            | _ -> ())
          ev.ev_compenv.ce_stack;
        (* The array of names ends at the last named slot: the stack may
           be shorter than [ev_stacksize]. *)
        let stack = ev.ev_compenv.ce_stack in
        let slots =
          if
            phys_equal stack last_names.last_stack
            && ev.ev_stacksize = last_names.last_stacksize
          then last_names.last_slots
          else
            let size = ref 0 in
            Ident.iter (fun _ i -> size := max !size (ev.ev_stacksize - i + 1)) stack;
            let slots = Array.make !size no_ident in
            Ident.iter (fun ident i -> slots.(ev.ev_stacksize - i) <- ident) stack;
            last_names.last_stack <- stack;
            last_names.last_stacksize <- ev.ev_stacksize;
            last_names.last_slots <- slots;
            slots
        in
        Int.Hashtbl.add
          events_by_pc
          ev.ev_pos
          { names = slots
          ; rec_env = Rec_env.get ev.ev_compenv
          ; modules
          ; source = unit.source
          ; loc = (if closure_locations then ev.ev_loc else Location.none)
          ; kind =
              (match ev.ev_kind with
              | Event_before -> Kind_before
              | Event_after _ | (Event_after_untyped [@if oxcaml]) -> Kind_after
              | Event_pseudo -> Kind_pseudo)
          ; info =
              (match ev.ev_info with
              | Event_function -> Info_function
              | Event_return _ -> Info_return
              | Event_other -> Info_other
              | ((Event_unyielding_call _) [@if oxcaml]) -> Info_unyielding_call)
          })

  let read_unit_events ~paths ~crcs ~orig debug evl =
    let modules = Ident.Tbl.create 17 in
    let last_names =
      { last_stack = Ident.empty; last_stacksize = 0; last_slots = [||] }
    in
    List.iter evl ~f:(read_event ~paths ~crcs ~orig ~modules ~last_names debug)

  let no_modules : modules = Ident.Tbl.create 0

  let is_module modules ident =
    match Ident.Tbl.find modules ident with
    | b -> b
    | exception Not_found -> false

  let crc_table crcs =
    let t = String.Hashtbl.create 17 in
    List.iter crcs ~f:(fun info ->
        String.Hashtbl.add
          t
          (Ocaml_compiler.Import_info.name info)
          (Ocaml_compiler.Import_info.crc info));
    t

  let read_events =
    let rewrite_path path =
      if Filename.is_relative path
      then path
      else
        match Build_path_prefix_map.get_build_path_prefix_map () with
        | Some map -> Build_path_prefix_map.rewrite (Build_path_prefix_map.flip map) path
        | None -> path
    in
    let read_paths ic : string list = List.map (input_value ic) ~f:rewrite_path in
    fun debug ~crcs ~includes ~orig ic ->
      let evl : debug_event list = input_value ic in
      let paths = read_paths ic @ includes in
      read_unit_events ~paths ~crcs ~orig debug evl

  let read_event_list debug ~crcs ~includes ~orig ic =
    read_events debug ~crcs:(crc_table crcs) ~includes ~orig ic

  let read t ~crcs ~includes ic =
    (* Built once: there is an event list per compilation unit *)
    let crcs = crc_table crcs in
    let len = input_binary_int ic in
    for _i = 0 to len - 1 do
      let orig = input_binary_int ic in
      read_events t ~crcs ~includes ~orig ic
    done

  let find { events_by_pc; _ } pc =
    match Int.Hashtbl.find_opt events_by_pc pc with
    | None -> [||], no_modules
    | Some { names; modules; _ } -> names, modules

  let find_rec { events_by_pc; _ } pc =
    try
      let { rec_env; _ } = Int.Hashtbl.find events_by_pc pc in
      let names = Ident.fold_name (fun ident i acc -> (i / 3, ident) :: acc) rec_env [] in
      List.sort names ~cmp:(fun (i, _) (j, _) -> compare i j)
    with Not_found -> []
  [@@if
    ocaml_version < (4, 14, 3) || (ocaml_version >= (5, 0) && ocaml_version < (5, 2, 0))]

  let find_rec { events_by_pc; _ } pc =
    try
      let { rec_env; _ } = Int.Hashtbl.find events_by_pc pc in
      let names =
        match rec_env with
        | Not_in_closure -> raise Not_found
        | In_closure { entries; _ } ->
            Ident.fold_name
              (fun ident ent acc ->
                match ent with
                | Function i -> (i / 3, ident) :: acc
                | Free_variable _ -> acc)
              entries
              []
      in
      List.sort names ~cmp:(fun (i, _) (j, _) -> compare i j)
    with Not_found -> []
  [@@if
    not
      (ocaml_version < (4, 14, 3)
      || (ocaml_version >= (5, 0) && ocaml_version < (5, 2, 0)))]

  let dummy_location (loc : Location.t) =
    loc.loc_start.pos_cnum = -1 || loc.loc_end.pos_cnum = -1

  (* We can have several events at the same location when a function
     application is followed by a branch target, typically due to some
     code like [if ... then f(); ...] : the event after the function
     application, and the event at the beginning of the continuation.
     Both events are interesting. They are returned by this function
     in the expected order: first after the function call, then before
     the continuation. *)
  let find_events events_by_pc pc =
    List.filter (Int.Hashtbl.find_all events_by_pc pc) ~f:(fun { loc; _ } ->
        not (dummy_location loc))

  let find_locs { events_by_pc; enabled; _ } pc =
    (* When the events are only read for the variable names, their
       locations are not needed: leaving them out of the code avoids
       constraining the optimizations. *)
    if not enabled then [] else find_events events_by_pc pc

  let event_location ~position { loc; source; _ } =
    let pos =
      match position with
      | After -> loc.Location.loc_end
      | Before -> loc.Location.loc_start
    in
    Parse_info.t_of_position ~src:source pos

  (* The location of a closure is not part of the code, and does not
     constrain the optimizations *)
  let find_loc { events_by_pc; closure_locations; _ } ~position pc =
    if not closure_locations
    then None
    else
      match find_events events_by_pc pc with
      | [] -> None
      | event :: _ -> Some (event_location ~position event)

  (* [unyielding_calls] is only populated when [t.unyielding_info] is set, so
     this always returns [May_yield] when the information is unwanted.
     Requiring the kind of call and the number of arguments to match protects
     against associating an event with the wrong instruction (the return
     address of a non-tail call may be the pc of a tail call, and vice
     versa). *)
  let call_yielding_kind { unyielding_calls; _ } ~call ~pc ~nargs =
    match Int.Hashtbl.find_opt unyielding_calls pc with
    | Some (call', n) ->
        let same_call_kind =
          match call, call' with
          | `Tail, `Tail | `Non_tail, `Non_tail -> true
          | `Tail, `Non_tail | `Non_tail, `Tail -> false
        in
        if same_call_kind && n = nargs then Unyielding else May_yield
    | None -> May_yield

  type summary =
    { is_empty : bool
    ; units : ml_unit UnitTable.t
    }

  let default_summary = { is_empty = true; units = UnitTable.create 0 }

  let summarize t = { is_empty = Int.Hashtbl.length t.events_by_pc = 0; units = t.units }

  let is_empty t = t.is_empty

  let paths (s : summary) ~units =
    let paths =
      UnitTable.fold
        (fun _ u acc -> if StringSet.mem u.module_name units then u.paths :: acc else acc)
        s.units
        []
    in
    StringSet.of_list (List.concat paths)
end

module Hints = struct
  type t = { hints : Optimization_hint.t Int.Hashtbl.t }

  let create () = { hints = Int.Hashtbl.create 17 }

  let read t ~orig ic =
    let l : (int * Ocaml_compiler.Hint.t) list = input_value ic in

    List.iter l ~f:(fun (pos, hint) ->
        match Ocaml_compiler.Hint.import hint with
        | Some hint -> Int.Hashtbl.add t.hints ((pos + orig) / 4) hint
        | None -> ())

  let read_section t ic =
    let len = input_binary_int ic in
    for _i = 0 to len - 1 do
      let orig = input_binary_int ic in
      read t ~orig ic
    done

  let find_opt t pc = Int.Hashtbl.find_opt t.hints pc

  let find_ccall_opt t pc =
    match Int.Hashtbl.find_opt t.hints pc with
    | Some (Hint_ccall h) -> Some h
    | _ -> None

  let find_immediate t pc =
    List.exists
      ~f:(fun (h : Optimization_hint.t) ->
        match h with
        | Hint_immediate -> true
        | _ -> false)
      (Int.Hashtbl.find_all t.hints pc)

  let find_variant t pc =
    List.exists
      ~f:(fun (h : Optimization_hint.t) ->
        match h with
        | Hint_variant -> true
        | _ -> false)
      (Int.Hashtbl.find_all t.hints pc)

  let find_int_equality_test t pc =
    List.exists
      ~f:(fun (h : Optimization_hint.t) ->
        match h with
        | Hint_int_equality_test -> true
        | _ -> false)
      (Int.Hashtbl.find_all t.hints pc)

  (* The kind of the value read by the instruction at [pc] *)
  let field_type t pc : Code.field_type =
    if find_immediate t pc then Immediate else Non_float

  let find_closures_opt t pc =
    match Int.Hashtbl.find_opt t.hints pc with
    | Some (Hint_closures l) -> Some l
    | _ -> None

  (* The primitive called by a C_CALL instruction, and its arguments.
     Depending on the hint, the call is specialized:
     - unsafe accesses to strings, bytes and bigstrings skip the bound check;
     - with JavaScript, comparisons of int32 and nativeint values, which are
       numbers, use the integer comparison primitives, and comparisons of
       int64 values use dedicated runtime functions;
     - with JavaScript, when the kind and layout of a bigarray are known and
       its elements are stored as is in its typed array, it is accessed by a
       primitive specialized to the layout. *)
  let extern (hint : Optimization_hint.ccall option) prim (args : Code.prim_arg list) :
      Code.prim * Code.prim_arg list =
    match Config.target (), prim, hint, args with
    | ( _
      , ( "caml_ba_uint8_get16"
        | "caml_ba_uint8_get32"
        | "caml_ba_uint8_get64"
        | "caml_ba_uint8_getf32"
        | "caml_string_get16"
        | "caml_string_get32"
        | "caml_string_get64"
        | "caml_string_getf32"
        | "caml_bytes_get16"
        | "caml_bytes_get32"
        | "caml_bytes_get64"
        | "caml_bytes_getf32"
        | "caml_ba_uint8_set16"
        | "caml_ba_uint8_set32"
        | "caml_ba_uint8_set64"
        | "caml_ba_uint8_setf32"
        | "caml_bytes_set16"
        | "caml_bytes_set32"
        | "caml_bytes_set64"
        | "caml_bytes_setf32" )
      , Some Hint_unsafe
      , _ ) -> Extern (prim ^ "u", hint), args
    | `JavaScript, "caml_equal", Some (Hint_int (Int32 | Nativeint)), _ ->
        Eq { int_only = false }, args
    | `JavaScript, "caml_notequal", Some (Hint_int (Int32 | Nativeint)), _ ->
        Neq { int_only = false }, args
    | `JavaScript, "caml_lessthan", Some (Hint_int (Int32 | Nativeint)), _ -> Lt, args
    | `JavaScript, "caml_lessequal", Some (Hint_int (Int32 | Nativeint)), _ -> Le, args
    | `JavaScript, "caml_greaterthan", Some (Hint_int (Int32 | Nativeint)), [ y; z ] ->
        Lt, [ z; y ]
    | `JavaScript, "caml_greaterequal", Some (Hint_int (Int32 | Nativeint)), [ y; z ] ->
        Le, [ z; y ]
    | `JavaScript, "caml_equal", Some (Hint_int Int64), _ ->
        Extern ("caml_int64_equal", None), args
    | `JavaScript, "caml_notequal", Some (Hint_int Int64), _ ->
        Extern ("caml_int64_notequal", None), args
    | `JavaScript, "caml_lessthan", Some (Hint_int Int64), _ ->
        Extern ("caml_int64_lessthan", None), args
    | `JavaScript, "caml_lessequal", Some (Hint_int Int64), _ ->
        Extern ("caml_int64_lessequal", None), args
    | `JavaScript, "caml_greaterthan", Some (Hint_int Int64), [ y; z ] ->
        Extern ("caml_int64_lessthan", None), [ z; y ]
    | `JavaScript, "caml_greaterequal", Some (Hint_int Int64), [ y; z ] ->
        Extern ("caml_int64_lessequal", None), [ z; y ]
    | ( `JavaScript
      , ( "caml_equal"
        | "caml_notequal"
        | "caml_lessthan"
        | "caml_lessequal"
        | "caml_greaterthan"
        | "caml_greaterequal" )
      , _
      , _ ) -> Extern (prim, None), args
    | ( `JavaScript
      , ( "caml_ba_get_1"
        | "caml_ba_get_2"
        | "caml_ba_get_3"
        | "caml_ba_set_1"
        | "caml_ba_set_2"
        | "caml_ba_set_3" )
      , Some
          (Hint_bigarray
             { unsafe
             ; kind =
                 ( Float32
                 | Float32_t
                 | Float64
                 | Int8_signed
                 | Int8_unsigned
                 | Int16_signed
                 | Int16_unsigned
                 | Int32
                 | Int
                 | Nativeint )
             ; layout
             })
      , _ ) ->
        let op =
          match String.drop_prefix ~prefix:"caml_ba_" prim with
          | Some op -> op
          | None -> assert false
        in
        ( Extern
            ( Printf.sprintf
                "caml_ba_%s_%s%s"
                (match layout with
                | C -> "c"
                | Fortran -> "fortran")
                (if unsafe then "unsafe_" else "")
                op
            , None )
        , args )
    | _ -> Extern (prim, hint), args
end

(* Block analysis *)
(* Detect each block *)
module Blocks : sig
  type t

  val analyse : bytecode -> t * Addr.Set.t

  val next : t -> int -> int

  val is_empty : t -> bool
end = struct
  type t = int array

  let add blocks pc = Addr.Set.add pc blocks

  let rec scan blocks starts repeats code pc len =
    if pc < len
    then
      match (get_instr_exn code pc).kind with
      | KNullary -> scan blocks starts repeats code (pc + 1) len
      | KUnary -> scan blocks starts repeats code (pc + 2) len
      | KBinary -> scan blocks starts repeats code (pc + 3) len
      | KNullaryCall -> scan blocks starts repeats code (pc + 1) len
      | KUnaryCall -> scan blocks starts repeats code (pc + 2) len
      | KBinaryCall -> scan blocks starts repeats code (pc + 3) len
      | KJump ->
          let offset = gets code (pc + 1) in
          let pc' = pc + offset + 1 in
          let repeats =
            if Addr.Set.mem pc' blocks then Addr.Set.add pc' repeats else repeats
          in
          let blocks = Addr.Set.add pc' blocks in
          let pc'' = pc + 2 in
          let starts = Addr.Set.add pc'' starts in
          scan blocks starts repeats code pc'' len
      | KCond_jump ->
          let offset = gets code (pc + 1) in
          let pc' = pc + offset + 1 in
          let repeats =
            if Addr.Set.mem pc' blocks then Addr.Set.add pc' repeats else repeats
          in
          let blocks = Addr.Set.add pc' blocks in
          scan blocks starts repeats code (pc + 2) len
      | KCmp_jump ->
          let offset = gets code (pc + 2) in
          let pc' = pc + offset + 2 in
          let repeats =
            if Addr.Set.mem pc' blocks then Addr.Set.add pc' repeats else repeats
          in
          let blocks = Addr.Set.add pc' blocks in
          scan blocks starts repeats code (pc + 3) len
      | KSwitch ->
          let sz = getu code (pc + 1) in
          let repeats = ref repeats in
          let blocks = ref blocks in
          let count = (sz land 0xffff) + (sz lsr 16) in
          for i = 0 to count - 1 do
            let offset = gets code (pc + 2 + i) in
            let pc' = pc + offset + 2 in
            if Addr.Set.mem pc' !blocks then repeats := Addr.Set.add pc' !repeats;
            blocks := Addr.Set.add pc' !blocks
          done;
          let pc'' = pc + 2 + count in
          let starts = Addr.Set.add pc'' starts in
          scan !blocks starts !repeats code pc'' len
      | KClosurerec ->
          let nfuncs = getu code (pc + 1) in
          scan blocks starts repeats code (pc + nfuncs + 3) len
      | KClosure -> scan blocks starts repeats code (pc + 3) len
      | KStop n ->
          let pc'' = pc + n + 1 in
          let starts = Addr.Set.add pc'' starts in
          scan blocks starts repeats code pc'' len
      | K_will_not_happen -> assert false
    else (
      assert (pc = len);
      blocks, starts, repeats)

  (* invariant: a.(i) <= x < a.(j) *)
  let rec find a i j x =
    assert (i < j);
    if i + 1 = j
    then a.(j)
    else
      let k = (i + j) / 2 in
      if a.(k) <= x then find a k j x else find a i k x

  let next blocks pc = find blocks 0 (Array.length blocks - 1) pc

  let is_empty x = Array.length x <= 1

  let analyse code =
    let len = String.length code / 4 in
    let blocks, starts, repeats =
      scan Addr.Set.empty Addr.Set.empty Addr.Set.empty code 0 len
    in
    let joins = Addr.Set.union repeats (Addr.Set.diff blocks starts) in
    let blocks = add blocks 0 in
    let blocks = add blocks len in
    Array.of_list (Addr.Set.elements blocks), joins
end

(* Parse constants *)
module Constants : sig
  val parse : ?with_desc:bool -> Obj.t -> Code.constant
  (** [with_desc] (default [true]): record the Introcaml descriptor of blocks *)

  val inlined : target:[ `JavaScript | `Wasm ] -> Code.constant -> bool
end = struct
  (* In order to check that two custom objects share the same kind, we
     compare their identifier.  The identifier is currently extracted
     from the marshaled value. *)
  let ident_of_custom x =
    (* Make sure tags are equal to custom_tag.
       Note that in javascript [0l] and [0n] are not encoded as custom blocks. *)
    if Obj.tag x <> Obj.custom_tag
    then None
    else
      try
        let bin = Marshal.to_string x [] in
        match Char.code bin.[20] with
        | 0x12 | 0x18 | 0x19 ->
            let last = String.index_from bin 21 '\000' in
            let name = String.sub bin ~pos:21 ~len:(last - 21) in
            Some name
        | _ -> assert false
      with _ -> assert false

  let same_ident x y =
    match y with
    | Some y -> String.equal x y
    | None -> false

  let ident_32 = ident_of_custom (Obj.repr 0l)

  let ident_64 = ident_of_custom (Obj.repr 0L)

  let ident_native = ident_of_custom (Obj.repr 0n)

  let ident_f32 = ident_of_custom (Obj.repr 0.s) [@@if oxcaml]

  external is_null : Obj.t -> bool = "%is_null" [@@if oxcaml]

  let is_null obj = is_null (Sys.opaque_identity obj) [@@if oxcaml]

  let is_null _ = false [@@if not oxcaml]

  (* Introcaml: the reserved header bits identify the block's descriptor *)
  let block_desc x = Block_desc.of_int (Obj.get_reserved x) [@@if introspect]

  let block_desc _ = Block_desc.none [@@if not introspect]

  (* When the compiler itself runs in JavaScript, floats are unboxed
     numbers, which [Obj.is_block] takes for integers. A number is an
     integer if it converts back and forth to an int without change (-0.
     does not). Float constants with an integral value in the int range,
     such as [1.], are thus still parsed as [Int]. This is harmless when
     generating JavaScript, where both are the same number. *)
  let is_unboxed_float x =
    match Sys.backend_type with
    | Other "js_of_ocaml" ->
        let f : float = Obj.magic x in
        not
          (Int64.equal
             (Int64.bits_of_float f)
             (Int64.bits_of_float (float_of_int (int_of_float f))))
    | Native | Bytecode | Other _ -> false

  let rec parse ?(with_desc = true) x =
    let parse x = parse ~with_desc x in
    if is_null x
    then Null_
    else if Obj.is_block x
    then
      let tag = Obj.tag x in
      if tag = Obj.string_tag
      then String (Obj.magic x : string)
      else if tag = Obj.double_tag
      then Float (Int64.bits_of_float (Obj.magic x : float))
      else if tag = Obj.double_array_tag
      then
        Float_array
          ( Array.init (Obj.size x) ~f:(fun i ->
                Int64.bits_of_float (Obj.double_field x i))
          , if with_desc then block_desc x else Block_desc.none )
      else if tag = Obj.custom_tag
      then
        match ident_of_custom x with
        | ((Some name) [@if oxcaml]) when same_ident name ident_f32 ->
            Float32 (Int64.bits_of_float ((Obj.magic x : float32) |> Float32.to_float))
        | Some name when same_ident name ident_32 ->
            let i : int32 = Obj.magic x in
            Int32 i
        | Some name when same_ident name ident_native ->
            let i : nativeint = Obj.magic x in
            NativeInt (Int32.of_nativeint_warning_on_overflow i)
        | Some name when same_ident name ident_64 -> Int64 (Obj.magic x : int64)
        | Some name ->
            failwith
              (Printf.sprintf
                 "parse_bytecode: Don't know what to do with custom block (%s)"
                 name)
        | None -> assert false
      else if tag < Obj.no_scan_tag
      then
        Tuple
          ( tag
          , Array.init (Obj.size x) ~f:(fun i -> parse (Obj.field x i))
          , Unknown
          , if with_desc then block_desc x else Block_desc.none )
      else assert false
    else if is_unboxed_float x
    then Float (Int64.bits_of_float (Obj.magic x : float))
    else
      let i : int = Obj.magic x in
      Int (Targetint.of_int_warning_on_overflow i)

  let inlined ~target c =
    match c with
    | String _ | NativeString _ -> false
    | Float _ -> true
    | Float32 _ -> true
    | Float_array _ -> false
    | Int64 _ -> false
    | Tuple _ -> false
    | Int _ -> true
    | Int32 _ | NativeInt _ -> (
        match target with
        | `JavaScript -> true
        | `Wasm -> false)
    | Null_ -> true
end

let const32 i = Constant (Int (Targetint.of_int32_exn i))

let const i = Constant (Int (Targetint.of_int_exn i))

(* Globals *)

module Literals = Hashtbl.Make (struct
  type t = Code.constant

  let equal = Code.Constant.equal

  let hash = Hashtbl.hash
end)

type globals =
  { mutable vars : Var.t option array
  ; mutable is_const : bool array
  ; mutable is_exported : bool array
  ; mutable named_value : Global_name.t option array
  ; mutable cache_ids : Var.t list
  ; constants : Code.constant array
  ; literals : Var.t Literals.t  (** Variables bound to non-inlined constants *)
  ; primitives : string array
  }

let make_globals size constants primitives =
  { vars = Array.make size None
  ; is_const = Array.make size false
  ; is_exported = Array.make size false
  ; named_value = Array.make size None
  ; cache_ids = []
  ; constants
  ; literals = Literals.create 16
  ; primitives
  }

let resize_array a len def =
  let b = Array.make len def in
  Array.blit ~src:a ~src_pos:0 ~dst:b ~dst_pos:0 ~len:(Array.length a);
  b

let resize_globals g size =
  g.vars <- resize_array g.vars size None;
  g.is_const <- resize_array g.is_const size false;
  g.is_exported <- resize_array g.is_exported size true;
  g.named_value <- resize_array g.named_value size None

(* State of the VM *)
module State = struct
  type elt =
    | Var of Var.t
    | Dummy of string
    | Unset

  let elt_to_var e =
    match e with
    | Var x -> x
    | _ -> assert false

  let print_elt f v =
    match v with
    | Var x -> Format.fprintf f "%a" Var.print x
    | Dummy _ -> Format.fprintf f "٭"
    | Unset -> Format.fprintf f "∅"

  type handler = { stack : elt list }

  type t =
    { accu : elt
    ; stack : elt list
    ; env : elt array
    ; env_offset : int
    ; handlers : handler list
    ; globals : globals
    ; immutable : unit Code.Var.Hashtbl.t
    ; reserved : Code.Block_desc.t
          (* Introcaml: descriptor of the next allocated block, set by
             NEXT_RESERVED_BITS and consumed by the following MAKEBLOCK *)
    }

  let set_reserved st reserved = { st with reserved }

  let next_reserved_bits st = st.reserved, { st with reserved = Block_desc.none }

  let fresh_var state =
    let x = Var.fresh () in
    x, { state with accu = Var x }

  let globals st = st.globals

  let size_globals st size =
    if size > Array.length st.globals.vars then resize_globals st.globals size

  let rec list_start n l =
    if n = 0
    then []
    else
      match l with
      | [] -> assert false
      | v :: r -> v :: list_start (n - 1) r

  let rec st_pop n st =
    if n = 0
    then st
    else
      match st with
      | [] -> assert false
      | _ :: r -> st_pop (n - 1) r

  let push st = { st with stack = st.accu :: st.stack }

  let pop n st = { st with stack = st_pop n st.stack }

  let acc n st = { st with accu = List.nth st.stack n }

  let env_acc n st = { st with accu = st.env.(st.env_offset + n) }

  let accu st = elt_to_var st.accu

  let stack_vars st =
    List.fold_left (st.accu :: st.stack) ~init:[] ~f:(fun l e ->
        match e with
        | Var x -> x :: l
        | Dummy _ | Unset -> l)

  let set_accu st x = { st with accu = Var x }

  let clear_accu st = { st with accu = Unset }

  let peek n st = elt_to_var (List.nth st.stack n)

  let grab n st = List.map (list_start n st.stack) ~f:elt_to_var, pop n st

  let rec st_assign s n x =
    match s with
    | [] -> assert false
    | y :: rem -> if n = 0 then x :: rem else y :: st_assign rem (n - 1) x

  let assign st n = { st with stack = st_assign st.stack n st.accu }

  let start_function state env offset =
    { state with accu = Unset; stack = []; env; env_offset = offset; handlers = [] }

  let start_block _current_pc state =
    let stack =
      List.fold_right state.stack ~init:[] ~f:(fun e stack ->
          match e with
          | Dummy x -> Dummy x :: stack
          | Unset -> Unset :: stack
          | Var x ->
              let y = Var.fork x in
              Var y :: stack)
    in
    let state = { state with stack } in
    match state.accu with
    | Dummy _ | Unset -> state
    | Var x ->
        let y, state = fresh_var state in
        Var.propagate_name x y;
        state

  let push_handler state =
    { state with handlers = { stack = state.stack } :: state.handlers }

  let pop_handler state = { state with handlers = List.tl state.handlers }

  let initial g immutable =
    { accu = Unset
    ; stack = []
    ; env = [||]
    ; env_offset = 0
    ; handlers = []
    ; globals = g
    ; immutable
    ; reserved = Block_desc.none
    }

  let rec print_stack f l =
    match l with
    | [] -> ()
    | v :: r -> Format.fprintf f "%a %a" print_elt v print_stack r

  let print_env f e =
    Array.iteri e ~f:(fun i v ->
        if i > 0 then Format.fprintf f " ";
        Format.fprintf f "%a" print_elt v)

  let print st =
    Format.eprintf
      "{ %a | %a | (%d) %a }@."
      print_elt
      st.accu
      print_stack
      st.stack
      st.env_offset
      print_env
      st.env

  let maybe_module ident =
    match (Ident.name ident).[0] with
    | 'A' .. 'Z' -> true
    | _ -> false

  let rec name_rec st i names modules s =
    if i < Array.length names
    then
      let ident = names.(i) in
      match s with
      | _ :: srem when phys_equal ident Debug.no_ident ->
          name_rec st (i + 1) names modules srem
      | Var v :: srem ->
          if
            maybe_module ident
            && (not (Code.Var.Hashtbl.mem st.immutable v))
            && Debug.is_module modules ident
          then Code.Var.Hashtbl.add st.immutable v ();
          let name = Ident.name ident in
          let generated =
            (String.length name > 1 && Char.equal name.[0] '*')
            ||
            match name with
            | "param" | "switcher" | "tag" -> true
            | _ -> false
          in
          Var.set_name v ~generated name;
          name_rec st (i + 1) names modules srem
      | _ -> assert false

  let name_vars st debug pc =
    if Debug.names debug
    then
      let names, modules = Debug.find debug pc in
      name_rec st 0 names modules st.stack

  let rec make_stack i state =
    if i = 0
    then [], state
    else
      let x, state = fresh_var state in
      let params, state = make_stack (pred i) (push state) in
      if debug_parser () then if i > 1 then Format.printf ", ";
      if debug_parser () then Format.printf "%a" Var.print x;
      x :: params, state
end

let primitive_name state i =
  let g = State.globals state in
  assert (i >= 0 && i < Array.length g.primitives);
  let prim = g.primitives.(i) in
  Primitive.add_external prim;
  prim

let access_global g i =
  match g.vars.(i) with
  | Some x -> x
  | None ->
      g.is_const.(i) <- true;
      let x = Var.fresh () in
      g.vars.(i) <- Some x;
      x

let register_global_instrs var ?name ?by_index rem =
  let rem =
    match by_index with
    | Some index ->
        Let
          ( Var.fresh ()
          , Prim
              ( Extern ("caml_register_global_by_index", None)
              , [ Pv var; Pc (Int (Targetint.of_int_exn index)) ] ) )
        :: rem
    | None -> rem
  in
  match name with
  | Some gn ->
      let prim =
        if Global_name.is_predef gn
        then "caml_register_global_predef"
        else "caml_register_global"
      in
      let name_pc =
        let name = Global_name.to_string gn in
        Pc
          (match Config.target () with
          | `JavaScript -> NativeString (Native_string.of_string name)
          | `Wasm -> String name)
      in
      Let (Var.fresh (), Prim (Extern (prim, None), [ Pv var; name_pc ])) :: rem
  | None -> rem

let register_global g i rem =
  if not g.is_exported.(i)
  then rem
  else
    match g.named_value.(i) with
    | None ->
        let var = access_global g i in
        register_global_instrs var ~by_index:i rem
    | Some (Glob_predef (Predef name) as gn) ->
        let var = access_global g i in
        Var.set_name var name;
        (* For wasm predefined exceptions, also register by index so that
           runtime functions (e.g. caml_raise_not_found in fail.wat) can
           find them in caml_global_data. *)
        let by_index =
          match Config.target () with
          | `Wasm -> Some i
          | `JavaScript -> None
        in
        register_global_instrs var ~name:gn ?by_index rem
    | Some (Glob_compunit (Compunit name) as gn) ->
        let var = access_global g i in
        Var.set_name var name;
        register_global_instrs var ~name:gn rem

let is_literal g i = i < Array.length g.constants && not g.is_exported.(i)

(* The compiler allocates a slot for each occurrence of a literal.
   Literals are immutable, so slots holding identical ones can share
   the same variable. *)
let share_literal g i =
  if Option.is_none g.vars.(i) && is_literal g i
  then g.vars.(i) <- Literals.find_opt g.literals g.constants.(i)

let get_global state instrs i =
  State.size_globals state (i + 1);
  let g = State.globals state in
  share_literal g i;
  match g.vars.(i) with
  | Some x ->
      (* Registered global *)
      if debug_parser () then Format.printf "(global access %a)@." Var.print x;
      x, State.set_accu state x, instrs
  | None -> (
      let target = Config.target () in
      if i < Array.length g.constants && Constants.inlined ~target g.constants.(i)
      then
        (* Inlined constant *)
        let x, state = State.fresh_var state in
        let cst = g.constants.(i) in
        x, state, Let (x, Constant cst) :: instrs
      else
        match i < Array.length g.constants, g.named_value.(i) with
        | true, _ | false, None ->
            (* Non-inlined constant, or reference to another compilation
               unit without a known name (e.g. toplevel).
               Some code is generated in a prelude to initialize [x]. *)
            g.is_const.(i) <- true;
            let x, state = State.fresh_var state in
            if debug_parser () then Format.printf "%a = CONST(%d)@." Var.print x i;
            g.vars.(i) <- Some x;
            if is_literal g i then Literals.add g.literals g.constants.(i) x;
            (match g.named_value.(i) with
            | None | Some (Glob_predef _) -> ()
            | Some (Glob_compunit (Compunit name)) -> (
                match Shape.Store.load ~name with
                | None -> ()
                | Some shape -> Shape.State.assign x shape));
            x, state, instrs
        | false, Some gn -> (
            (* Reference to another compilation unit in case of separate
               compilation. *)
            let name = Global_name.to_string gn in
            let x, state = State.fresh_var state in
            Var.set_name x name;
            if debug_parser () then Format.printf "%a = get_global(%s)@." Var.print x name;
            (match gn with
            | Glob_predef _ -> ()
            | Glob_compunit (Compunit name) -> (
                match Shape.Store.load ~name with
                | None -> ()
                | Some shape -> Shape.State.assign x shape));
            match Config.target () with
            | `JavaScript ->
                (* Cache the var and mark as const; the prelude will
                   initialize it with a single caml_get_global
                   or caml_get_global_predef call. *)
                g.is_const.(i) <- true;
                g.vars.(i) <- Some x;
                x, state, instrs
            | `Wasm ->
                let prim =
                  if Global_name.is_predef gn
                  then "caml_get_global_predef"
                  else "caml_get_global"
                in
                ( x
                , state
                , Let (x, Prim (Extern (prim, None), [ Pc (String name) ])) :: instrs )))

(* These tables are filled incrementally, one block at a time: we use
   hash tables rather than persistent maps, which would be costly to
   update. *)
let tagged_blocks : State.t Addr.Hashtbl.t = Addr.Hashtbl.create 1024

let compiled_blocks : (State.t option * instr list * last) Addr.Hashtbl.t =
  Addr.Hashtbl.create 1024

let clo_offset_3 = 3

type compile_info =
  { blocks : Blocks.t
  ; joins : Addr.Set.t
  ; code : string
  ; limit : int
  ; debug : Debug.t
  ; hints : Hints.t
  }

let string_of_addr debug_data addr =
  List.map
    (Debug.find_locs debug_data addr)
    ~f:(fun { Debug.source = src; loc; kind; _ } ->
      let pos (p : Lexing.position) =
        Printf.sprintf "%d:%d" p.pos_lnum (p.pos_cnum - p.pos_bol)
      in
      let file =
        match src with
        | None -> "<unknown>"
        | Some file -> file
      in
      let kind =
        match kind with
        | Kind_before -> "(before)"
        | Kind_after -> "(after)"
        | Kind_pseudo -> "(pseudo)"
      in
      Printf.sprintf "%s:%s-%s %s" file (pos loc.loc_start) (pos loc.loc_end) kind)

let is_immutable _instr infos pc =
  match Hints.find_opt infos.hints pc with
  | Some Optimization_hint.Hint_immutable_block -> Immutable
  | _ -> Maybe_mutable

(* Decode the operands of the CONTINUE / DISCONTINUE /
   DISCONTINUE_WITH_BACKTRACE bytecode instructions (and their tail-call
   variants). [accu] holds the continuation, and the payload (the value to
   return, or the exception to raise, possibly followed by a backtrace) is
   on the stack. The bytecode interpreter is responsible for unpacking the
   continuation into a stack pointer and a [last_fiber]. We mimic that
   unpacking at the IR level so that the rest of the pipeline can work with
   the [%continue stack value tail] / [%discontinue stack exn tail] /
   [%discontinue_with_backtrace stack exn bt tail] primitives. *)
(* Decode the operands of the RESUME / RESUMETERM bytecode instructions.
   In OxCaml, %resume takes a continuation directly: [accu] holds the
   continuation, and the bytecode interpreter is responsible for unpacking it
   into a stack pointer and a [last_fiber]. We mimic that unpacking at the
   IR level so that the rest of the pipeline keeps working with the
   four-argument [%resume stack f arg tail] primitive. *)
let read_resume_args state =
  let cont = State.accu state in
  let func = State.peek 0 state in
  let arg = State.peek 1 state in
  let state = State.pop 2 state in
  let last = Var.fresh_n "last" in
  let stack = Var.fresh_n "stack" in
  let prelude =
    [ Let (last, Field (cont, 1, Non_float))
    ; Let (stack, Prim (Extern ("caml_continuation_use_noexc", None), [ Pv cont ]))
    ]
  in
  state, prelude, stack, func, arg, Pv last
[@@if oxcaml]

let read_resume_args state =
  let stack = State.accu state in
  let func = State.peek 0 state in
  let arg = State.peek 1 state in
  let state, tail =
    if
      Ocaml_version.compare Ocaml_version.current [ 5; 2 ] < 0
      || Ocaml_version.compare Ocaml_version.current [ 5; 6 ] >= 0
    then State.pop 2 state, Pc (Int (Targetint.of_int_exn 0))
    else
      let tail = State.peek 2 state in
      State.pop 3 state, Pv tail
  in
  state, [], stack, func, arg, tail
[@@if not oxcaml]

let read_cont state ~nargs =
  let cont = State.accu state in
  let args = Array.init nargs ~f:(fun i -> State.peek i state) in
  let state = State.pop nargs state in
  let last = Var.fresh_n "last" in
  let stack = Var.fresh_n "stack" in
  let prelude =
    [ Let (last, Field (cont, 1, Non_float))
    ; Let (stack, Prim (Extern ("caml_continuation_use_noexc", None), [ Pv cont ]))
    ]
  in
  state, prelude, stack, args, Pv last

let rec compile_block blocks joins hints debug_data code pc state : unit =
  match Addr.Hashtbl.find_opt tagged_blocks pc with
  | Some old_state -> (
      (* Check that the shape of the stack is compatible with the one used to compile the block *)
      let rec check (xs : State.elt list) (ys : State.elt list) =
        match xs, ys with
        | Var _ :: xs, Var _ :: ys -> check xs ys
        | Dummy _ :: xs, Dummy _ :: ys -> check xs ys
        | Unset :: _, _ -> assert false
        | _, Unset :: _ -> assert false
        | [], [] -> ()
        | Var _ :: _, Dummy _ :: _ -> assert false
        | Dummy _ :: _, Var _ :: _ -> assert false
        | _ :: _, [] -> assert false
        | [], _ :: _ -> assert false
      in
      check old_state.State.stack state.State.stack;
      match old_state.State.accu, state.State.accu with
      | Dummy _, Dummy _ -> ()
      | Var _, Var _ -> ()
      | Unset, Unset -> ()
      | Var _, Dummy _ -> assert false
      | Dummy _, Var _ -> assert false
      | Unset, _ -> assert false
      | _, Unset -> assert false)
  | None -> (
      let limit = Blocks.next blocks pc in
      assert (limit > pc);
      if debug_parser () then Format.eprintf "Compiling from %d to %d@." pc (limit - 1);
      let state = if Addr.Set.mem pc joins then State.start_block pc state else state in
      Addr.Hashtbl.replace tagged_blocks pc state;
      let instr, last, state' =
        compile { blocks; joins; code; limit; debug = debug_data; hints } pc state []
      in
      assert (not (Addr.Hashtbl.mem compiled_blocks pc));
      (* When jumping to a block that was already visited and the
         [accu] was [Unset] for that block, we make the current accu
         [Unset] *)
      let adjust_state pc =
        match state', Addr.Hashtbl.find_opt tagged_blocks pc with
        | _, None -> state'
        | { State.accu = Var _; _ }, Some { State.accu = Unset; _ } ->
            State.clear_accu state'
        | _, _ -> state'
      in
      let mk_cont ((pc, _) as cont) =
        if Addr.Set.mem pc joins
        then
          let state = adjust_state pc in
          pc, State.stack_vars state
        else cont
      in
      let last =
        match last with
        | Branch cont -> Branch (mk_cont cont)
        | Cond (x, cont1, cont2) ->
            if cont_equal cont1 cont2
            then Branch (mk_cont cont1)
            else Cond (x, mk_cont cont1, mk_cont cont2)
        | Poptrap cont -> Poptrap (mk_cont cont)
        | Switch (x, a) -> Switch (x, Array.map a ~f:mk_cont)
        | Raise _ | Return _ | Stop -> last
        | Pushtrap _ -> assert false
      in
      Addr.Hashtbl.replace
        compiled_blocks
        pc
        ((if Addr.Set.mem pc joins then Some state else None), List.rev instr, last);
      match last with
      | Branch (pc', _) ->
          compile_block blocks joins hints debug_data code pc' (adjust_state pc')
      | Cond (_, (pc1, _), (pc2, _)) ->
          compile_block blocks joins hints debug_data code pc1 (adjust_state pc1);
          compile_block blocks joins hints debug_data code pc2 (adjust_state pc2)
      | Poptrap (_, _) -> ()
      | Switch (_, _) -> ()
      | Raise _ | Return _ | Stop -> ()
      | Pushtrap _ -> assert false)

and compile infos pc state (instrs : instr list) =
  if debug_parser () then State.print state;
  assert (pc <= infos.limit);
  if debug_parser ()
  then
    List.iter (string_of_addr infos.debug pc) ~f:(fun s ->
        Format.eprintf "@@@@ %s @@@@@." s);

  let instrs =
    let push_event position event instrs =
      match instrs with
      | Event _ :: instrs | instrs ->
          Event (Debug.event_location ~position event) :: instrs
    in
    List.fold_left
      (Debug.find_locs infos.debug pc)
      ~init:instrs
      ~f:(fun instrs (event : Debug.event) ->
        match event, instrs with
        | { kind = Kind_pseudo; info = Info_other; _ }, _ ->
            (* Ignore allocation events (not very interesting) *)
            if debug_parser () then Format.eprintf "Ignored allocation event@.";
            instrs
        | ( { kind = Kind_pseudo | Kind_after; info = Info_return; _ }
          , (Let (_, (Apply _ | Prim _)) as i) :: rem )
        | ( { kind = Kind_pseudo | Kind_after; info = Info_unyielding_call; _ }
          , (Let (_, Apply _) as i) :: rem ) ->
            (* Event after a call. If it is followed by another event,
               it may have been weakened to a pseudo-event but kept
               for stack traces. For calls that have been proven not to
               perform an effect, the event at the return address
               carries [Event_unyielding_call] instead of
               [Event_return]. *)
            if debug_parser () then Format.eprintf "Added event across call@.";
            push_event After event (i :: push_event Before event rem)
        | { kind = Kind_pseudo; info = Info_function; _ }, [] ->
            (* At beginning of function *)
            if debug_parser () then Format.eprintf "Added event at function start@.";
            push_event Before event instrs
        | ( { kind = Kind_after | Kind_pseudo
            ; info = Info_return | Info_unyielding_call
            ; _
            }
          , _ ) ->
            (* This also ignores pseudo events marking unyielding tail
               calls, which are located at the pc of the appterm
               instruction itself; they are consulted separately, when
               translating the appterm instruction. *)
            if debug_parser ()
            then
              Format.eprintf "Ignored useless event (beginning of a block after a call)@.";
            instrs
        | { kind = Kind_after; info = Info_other; _ }, _ ->
            if debug_parser ()
            then Format.eprintf "Ignored useless event (before a raise)@.";
            (* We already have an event for the exception. The
               compiler add these events for stack traces. *)
            instrs
        | { kind = Kind_before; info = Info_other; _ }, _
        | { kind = Kind_before | Kind_pseudo; info = Info_function; _ }, _ ->
            if debug_parser () then Format.eprintf "added event@.";
            push_event Before event instrs
        | { kind = Kind_after; info = Info_function; _ }, _
        | { kind = Kind_before; info = Info_return | Info_unyielding_call; _ }, _ ->
            (* Nonsensical events *)
            assert false)
  in

  if pc = infos.limit
  then
    if
      (* stop if we reach end_of_code (ie when compiling cmo) *)
      pc = String.length infos.code / 4
    then (
      if debug_parser () then Format.eprintf "Stop@.";
      instrs, Stop, state)
    else (
      State.name_vars state infos.debug pc;
      if debug_parser ()
      then Format.eprintf "Branch %d (%a) @." pc Print.var_list (State.stack_vars state);
      instrs, Branch (pc, []), state)
  else (
    if debug_parser () then Format.eprintf "%4d " pc;
    State.name_vars state infos.debug pc;
    let code = infos.code in
    let instr = get_instr_exn code pc in
    if debug_parser () then Format.eprintf "%08x %s@." instr.opcode instr.name;

    match instr.Instr.code with
    | ACC0 -> compile infos (pc + 1) (State.acc 0 state) instrs
    | ACC1 -> compile infos (pc + 1) (State.acc 1 state) instrs
    | ACC2 -> compile infos (pc + 1) (State.acc 2 state) instrs
    | ACC3 -> compile infos (pc + 1) (State.acc 3 state) instrs
    | ACC4 -> compile infos (pc + 1) (State.acc 4 state) instrs
    | ACC5 -> compile infos (pc + 1) (State.acc 5 state) instrs
    | ACC6 -> compile infos (pc + 1) (State.acc 6 state) instrs
    | ACC7 -> compile infos (pc + 1) (State.acc 7 state) instrs
    | ACC ->
        let n = getu code (pc + 1) in
        compile infos (pc + 2) (State.acc n state) instrs
    | PUSH -> compile infos (pc + 1) (State.push state) instrs
    | PUSHACC0 -> compile infos (pc + 1) (State.acc 0 (State.push state)) instrs
    | PUSHACC1 -> compile infos (pc + 1) (State.acc 1 (State.push state)) instrs
    | PUSHACC2 -> compile infos (pc + 1) (State.acc 2 (State.push state)) instrs
    | PUSHACC3 -> compile infos (pc + 1) (State.acc 3 (State.push state)) instrs
    | PUSHACC4 -> compile infos (pc + 1) (State.acc 4 (State.push state)) instrs
    | PUSHACC5 -> compile infos (pc + 1) (State.acc 5 (State.push state)) instrs
    | PUSHACC6 -> compile infos (pc + 1) (State.acc 6 (State.push state)) instrs
    | PUSHACC7 -> compile infos (pc + 1) (State.acc 7 (State.push state)) instrs
    | PUSHACC ->
        let n = getu code (pc + 1) in
        compile infos (pc + 2) (State.acc n (State.push state)) instrs
    | POP ->
        let n = getu code (pc + 1) in
        compile infos (pc + 2) (State.pop n state) instrs
    | ASSIGN ->
        let n = getu code (pc + 1) in
        let accu = State.accu state in
        let state = State.assign state n in
        let stack_size = List.length state.stack in
        let x, state = State.fresh_var state in
        let instrs =
          (* If the assigned variable is used in an exception handler,
             we register that from now on the parameter [dest] should
             be bound to the value of [accu] when entering the
             exception handler.
             For the optimization phases, [Assign (dest, acccu)] is
             interpreted as: [accu] is a possible value for parameter
             [dest]. For code generation, this is implemented as an
             assignment.
             For this to make sense, the intermediate code generated
             for [PUSHTRAP] is such that [dest] is in scope at this
             point but is only used in the exception handler.
          *)
          List.fold_left
            state.handlers
            ~init:(Let (x, const 0) :: instrs)
            ~f:(fun acc (handler : State.handler) ->
              let handler_stack_size = List.length handler.stack in
              let diff = stack_size - handler_stack_size in
              if n >= diff
              then
                let dest = State.elt_to_var (List.nth handler.stack (n - diff)) in
                Assign (dest, accu) :: acc
              else acc)
        in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile infos (pc + 2) state instrs
    | ENVACC1 -> compile infos (pc + 1) (State.env_acc 1 state) instrs
    | ENVACC2 -> compile infos (pc + 1) (State.env_acc 2 state) instrs
    | ENVACC3 -> compile infos (pc + 1) (State.env_acc 3 state) instrs
    | ENVACC4 -> compile infos (pc + 1) (State.env_acc 4 state) instrs
    | ENVACC ->
        let n = getu code (pc + 1) in
        compile infos (pc + 2) (State.env_acc n state) instrs
    | PUSHENVACC1 -> compile infos (pc + 1) (State.env_acc 1 (State.push state)) instrs
    | PUSHENVACC2 -> compile infos (pc + 1) (State.env_acc 2 (State.push state)) instrs
    | PUSHENVACC3 -> compile infos (pc + 1) (State.env_acc 3 (State.push state)) instrs
    | PUSHENVACC4 -> compile infos (pc + 1) (State.env_acc 4 (State.push state)) instrs
    | PUSHENVACC ->
        let n = getu code (pc + 1) in
        compile infos (pc + 2) (State.env_acc n (State.push state)) instrs
    | PUSH_RETADDR ->
        compile
          infos
          (pc + 2)
          { state with
            State.stack =
              (* See interp.c *)
              State.Dummy "push_retaddr(retaddr)"
              :: State.Dummy "push_retaddr(env)"
              :: State.Dummy "push_retaddr(extra_args)"
              :: state.State.stack
          }
          instrs
    | APPLY ->
        let n = getu code (pc + 1) in
        let f = State.accu state in
        let x, state = State.fresh_var state in
        let args, state = State.grab n state in
        (* For non-tail calls, unyielding-call events are located at the return
           address, that is, the pc following the apply instruction. *)
        let yielding =
          Debug.call_yielding_kind infos.debug ~call:`Non_tail ~pc:(pc + 2) ~nargs:n
        in
        if debug_parser ()
        then (
          Format.printf "%a = %a(" Var.print x Var.print f;
          for i = 0 to n - 1 do
            if i > 0 then Format.printf ", ";
            Format.printf "%a" Var.print (List.nth args i)
          done;
          Format.printf ")@.");
        compile
          infos
          (pc + 2)
          (State.pop 3 state)
          (Let (x, Apply { f; args; exact = false; yielding }) :: instrs)
    | APPLY1 ->
        let f = State.accu state in
        let x, state = State.fresh_var state in
        let y = State.peek 0 state in
        let yielding =
          Debug.call_yielding_kind infos.debug ~call:`Non_tail ~pc:(pc + 1) ~nargs:1
        in
        if debug_parser ()
        then Format.printf "%a = %a(%a)@." Var.print x Var.print f Var.print y;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Apply { f; args = [ y ]; exact = false; yielding }) :: instrs)
    | APPLY2 ->
        let f = State.accu state in
        let x, state = State.fresh_var state in
        let y = State.peek 0 state in
        let z = State.peek 1 state in
        let yielding =
          Debug.call_yielding_kind infos.debug ~call:`Non_tail ~pc:(pc + 1) ~nargs:2
        in
        if debug_parser ()
        then
          Format.printf
            "%a = %a(%a, %a)@."
            Var.print
            x
            Var.print
            f
            Var.print
            y
            Var.print
            z;
        compile
          infos
          (pc + 1)
          (State.pop 2 state)
          (Let (x, Apply { f; args = [ y; z ]; exact = false; yielding }) :: instrs)
    | APPLY3 ->
        let f = State.accu state in
        let x, state = State.fresh_var state in
        let y = State.peek 0 state in
        let z = State.peek 1 state in
        let t = State.peek 2 state in
        let yielding =
          Debug.call_yielding_kind infos.debug ~call:`Non_tail ~pc:(pc + 1) ~nargs:3
        in
        if debug_parser ()
        then
          Format.printf
            "%a = %a(%a, %a, %a)@."
            Var.print
            x
            Var.print
            f
            Var.print
            y
            Var.print
            z
            Var.print
            t;
        compile
          infos
          (pc + 1)
          (State.pop 3 state)
          (Let (x, Apply { f; args = [ y; z; t ]; exact = false; yielding }) :: instrs)
    | APPTERM ->
        let n = getu code (pc + 1) in
        let f = State.accu state in
        let l, state = State.grab n state in
        (* For tail calls, unyielding-call events are located at the pc of the
           appterm instruction itself. *)
        let yielding = Debug.call_yielding_kind infos.debug ~call:`Tail ~pc ~nargs:n in
        if debug_parser ()
        then (
          Format.printf "return %a(" Var.print f;
          for i = 0 to n - 1 do
            if i > 0 then Format.printf ", ";
            Format.printf "%a" Var.print (List.nth l i)
          done;
          Format.printf ")@.");
        let x, state = State.fresh_var state in
        Let (x, Apply { f; args = l; exact = false; yielding }) :: instrs, Return x, state
    | APPTERM1 ->
        let f = State.accu state in
        let x = State.peek 0 state in
        let yielding = Debug.call_yielding_kind infos.debug ~call:`Tail ~pc ~nargs:1 in
        if debug_parser () then Format.printf "return %a(%a)@." Var.print f Var.print x;
        let y, state = State.fresh_var state in
        ( Let (y, Apply { f; args = [ x ]; exact = false; yielding }) :: instrs
        , Return y
        , state )
    | APPTERM2 ->
        let f = State.accu state in
        let x = State.peek 0 state in
        let y = State.peek 1 state in
        let yielding = Debug.call_yielding_kind infos.debug ~call:`Tail ~pc ~nargs:2 in
        if debug_parser ()
        then Format.printf "return %a(%a, %a)@." Var.print f Var.print x Var.print y;
        let z, state = State.fresh_var state in
        ( Let (z, Apply { f; args = [ x; y ]; exact = false; yielding }) :: instrs
        , Return z
        , state )
    | APPTERM3 ->
        let f = State.accu state in
        let x = State.peek 0 state in
        let y = State.peek 1 state in
        let z = State.peek 2 state in
        let yielding = Debug.call_yielding_kind infos.debug ~call:`Tail ~pc ~nargs:3 in
        if debug_parser ()
        then
          Format.printf
            "return %a(%a, %a, %a)@."
            Var.print
            f
            Var.print
            x
            Var.print
            y
            Var.print
            z;
        let t, state = State.fresh_var state in
        ( Let (t, Apply { f; args = [ x; y; z ]; exact = false; yielding }) :: instrs
        , Return t
        , state )
    | RETURN ->
        let x = State.accu state in

        if debug_parser () then Format.printf "return %a@." Var.print x;
        instrs, Return x, state
    | RESTART -> assert false
    | GRAB -> assert false
    | CLOSURE ->
        let nvars = getu code (pc + 1) in
        let addr = pc + gets code (pc + 2) + 2 in
        let state = if nvars > 0 then State.push state else state in

        let vals, state = State.grab nvars state in
        let x, state = State.fresh_var state in
        let env = List.map vals ~f:(fun x -> State.Var x) in
        let env =
          let code = State.Dummy "closure(code)" in
          let closure_info = State.Dummy "closure(info)" in
          code :: closure_info :: env
        in
        let env = Array.of_list env in
        if debug_parser () then Format.printf "fun %a (" Var.print x;
        let nparams, addr =
          match (get_instr_exn code addr).Instr.code with
          | GRAB -> getu code (addr + 1) + 1, addr + 2
          | _ -> 1, addr
        in
        let state' = State.start_function state env 0 in
        let params, state' = State.make_stack nparams state' in
        if debug_parser () then Format.printf ") {@.";
        let state' = State.clear_accu state' in
        compile_block infos.blocks infos.joins infos.hints infos.debug code addr state';
        if debug_parser () then Format.printf "}@.";
        let closure_hint =
          match Hints.find_closures_opt infos.hints pc with
          | Some [ h ] -> Some h
          | _ -> None
        in
        compile
          infos
          (pc + 3)
          state
          (Let
             ( x
             , Closure
                 ( List.rev params
                 , (addr, [])
                 , (closure_hint, Debug.find_loc infos.debug ~position:After addr) ) )
          :: instrs)
    | CLOSUREREC ->
        let nfuncs = getu code (pc + 1) in
        let nvars = getu code (pc + 2) in
        let state = if nvars > 0 then State.push state else state in
        let vals, state = State.grab nvars state in

        let state = ref state in
        let vars = ref [] in
        let rec_names = ref (Debug.find_rec infos.debug (pc + 3 + gets code (pc + 3))) in
        for i = 0 to nfuncs - 1 do
          let x, st = State.fresh_var !state in
          (match !rec_names with
          | (j, ident) :: rest ->
              assert (j = i);
              Var.set_name x (Ident.name ident);
              rec_names := rest
          | [] -> ());
          vars := (i, x) :: !vars;
          state := State.push st
        done;
        let env = ref (List.map vals ~f:(fun x -> State.Var x)) in
        List.iter !vars ~f:(fun (i, x) ->
            let code = State.Var x in
            let closure_info = State.Dummy "closurerec(info)" in
            env := code :: closure_info :: !env;
            if i > 0
            then
              let infix_tag = State.Dummy "closurerec(infix_tag)" in
              env := infix_tag :: !env);
        let env = Array.of_list !env in
        let state = !state in
        let closure_hints =
          match Hints.find_closures_opt infos.hints pc with
          | Some l ->
              let a = Array.of_list l in
              assert (Array.length a = nfuncs);
              Some a
          | None -> None
        in
        let instrs =
          List.fold_left (List.rev !vars) ~init:instrs ~f:(fun instr (i, x) ->
              let addr = pc + 3 + gets code (pc + 3 + i) in
              if debug_parser () then Format.printf "fun %a (" Var.print x;
              let nparams, addr =
                match (get_instr_exn code addr).Instr.code with
                | GRAB -> getu code (addr + 1) + 1, addr + 2
                | _ -> 1, addr
              in
              let offset = i * clo_offset_3 in
              let state' = State.start_function state env offset in
              let params, state' = State.make_stack nparams state' in
              if debug_parser () then Format.printf ") {@.";
              let state' = State.clear_accu state' in
              compile_block
                infos.blocks
                infos.joins
                infos.hints
                infos.debug
                code
                addr
                state';
              if debug_parser () then Format.printf "}@.";
              let closure_hint = Option.map ~f:(fun a -> a.(i)) closure_hints in
              Let
                ( x
                , Closure
                    ( List.rev params
                    , (addr, [])
                    , (closure_hint, Debug.find_loc infos.debug ~position:After addr) ) )
              :: instr)
        in
        compile infos (pc + 3 + nfuncs) (State.acc (nfuncs - 1) state) instrs
    | OFFSETCLOSUREM3 ->
        compile infos (pc + 1) (State.env_acc (-clo_offset_3) state) instrs
    | OFFSETCLOSURE0 -> compile infos (pc + 1) (State.env_acc 0 state) instrs
    | OFFSETCLOSURE3 -> compile infos (pc + 1) (State.env_acc clo_offset_3 state) instrs
    | OFFSETCLOSURE ->
        let n = gets code (pc + 1) in
        compile infos (pc + 2) (State.env_acc n state) instrs
    | PUSHOFFSETCLOSUREM3 ->
        let state = State.push state in
        compile infos (pc + 1) (State.env_acc (-clo_offset_3) state) instrs
    | PUSHOFFSETCLOSURE0 ->
        let state = State.push state in
        compile infos (pc + 1) (State.env_acc 0 state) instrs
    | PUSHOFFSETCLOSURE3 ->
        let state = State.push state in
        compile infos (pc + 1) (State.env_acc clo_offset_3 state) instrs
    | PUSHOFFSETCLOSURE ->
        let state = State.push state in
        let n = gets code (pc + 1) in
        compile infos (pc + 2) (State.env_acc n state) instrs
    | GETGLOBAL ->
        let i = getu code (pc + 1) in
        let _, state, instrs = get_global state instrs i in
        compile infos (pc + 2) state instrs
    | PUSHGETGLOBAL ->
        let state = State.push state in
        let i = getu code (pc + 1) in
        let _, state, instrs = get_global state instrs i in
        compile infos (pc + 2) state instrs
    | GETGLOBALFIELD ->
        let i = getu code (pc + 1) in
        let x, state, instrs = get_global state instrs i in
        let j = getu code (pc + 2) in
        let y, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = %a[%d]@." Var.print y Var.print x j;
        Shape.State.propagate x j y;
        compile
          infos
          (pc + 3)
          state
          (Let (y, Field (x, j, Hints.field_type infos.hints pc)) :: instrs)
    | PUSHGETGLOBALFIELD ->
        let state = State.push state in

        let i = getu code (pc + 1) in
        let x, state, instrs = get_global state instrs i in
        let j = getu code (pc + 2) in
        let y, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = %a[%d]@." Var.print y Var.print x j;
        Shape.State.propagate x j y;
        compile
          infos
          (pc + 3)
          state
          (Let (y, Field (x, j, Hints.field_type infos.hints pc)) :: instrs)
    | SETGLOBAL ->
        let i = getu code (pc + 1) in
        State.size_globals state (i + 1);
        let y = State.accu state in
        let g = State.globals state in

        assert (Option.is_none g.vars.(i));
        if debug_parser () then Format.printf "(global %d) = %a@." i Var.print y;
        g.vars.(i) <- Some y;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        let instrs = register_global g i instrs in
        Code.Var.Hashtbl.add state.immutable (access_global g i) ();
        compile infos (pc + 2) state (Let (x, const 0) :: instrs)
    | ATOM0 ->
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = ATOM(0)@." Var.print x;
        let imm = is_immutable instr infos pc in
        compile
          infos
          (pc + 1)
          state
          (Let (x, Block (0, [||], Unknown, imm, Block_desc.none)) :: instrs)
    | ATOM ->
        let i = getu code (pc + 1) in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = ATOM(%d)@." Var.print x i;
        let imm = is_immutable instr infos pc in
        compile
          infos
          (pc + 2)
          state
          (Let (x, Block (i, [||], Unknown, imm, Block_desc.none)) :: instrs)
    | PUSHATOM0 ->
        let state = State.push state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = ATOM(0)@." Var.print x;
        let imm = is_immutable instr infos pc in
        compile
          infos
          (pc + 1)
          state
          (Let (x, Block (0, [||], Unknown, imm, Block_desc.none)) :: instrs)
    | PUSHATOM ->
        let state = State.push state in

        let i = getu code (pc + 1) in
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = ATOM(%d)@." Var.print x i;
        let imm = is_immutable instr infos pc in
        compile
          infos
          (pc + 2)
          state
          (Let (x, Block (i, [||], Unknown, imm, Block_desc.none)) :: instrs)
    | MAKE_FAUX_MIXEDBLOCK | MAKEBLOCK ->
        let size = getu code (pc + 1) in
        let tag = getu code (pc + 2) in
        let state = State.push state in

        let x, state = State.fresh_var state in
        let contents, state = State.grab size state in
        if debug_parser ()
        then (
          Format.printf "%a = { " Var.print x;
          for i = 0 to size - 1 do
            Format.printf "%d = %a; " i Var.print (List.nth contents i)
          done;
          Format.printf "}@.");
        let imm = is_immutable instr infos pc in
        let desc, state = State.next_reserved_bits state in
        compile
          infos
          (pc + 3)
          state
          (Let (x, Block (tag, Array.of_list contents, Unknown, imm, desc)) :: instrs)
    | MAKEBLOCK1 ->
        let tag = getu code (pc + 1) in
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = { 0 = %a; }@." Var.print x Var.print y;
        let imm = is_immutable instr infos pc in
        let desc, state = State.next_reserved_bits state in
        compile
          infos
          (pc + 2)
          state
          (Let (x, Block (tag, [| y |], Unknown, imm, desc)) :: instrs)
    | MAKEBLOCK2 ->
        let tag = getu code (pc + 1) in
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf "%a = { 0 = %a; 1 = %a; }@." Var.print x Var.print y Var.print z;
        let imm = is_immutable instr infos pc in
        let desc, state = State.next_reserved_bits state in
        compile
          infos
          (pc + 2)
          (State.pop 1 state)
          (Let (x, Block (tag, [| y; z |], Unknown, imm, desc)) :: instrs)
    | MAKEBLOCK3 ->
        let tag = getu code (pc + 1) in
        let y = State.accu state in
        let z = State.peek 0 state in
        let t = State.peek 1 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf
            "%a = { 0 = %a; 1 = %a; 2 = %a }@."
            Var.print
            x
            Var.print
            y
            Var.print
            z
            Var.print
            t;
        let imm = is_immutable instr infos pc in
        let desc, state = State.next_reserved_bits state in
        compile
          infos
          (pc + 2)
          (State.pop 2 state)
          (Let (x, Block (tag, [| y; z; t |], Unknown, imm, desc)) :: instrs)
    | MAKEFLOATBLOCK ->
        let size = getu code (pc + 1) in
        let state = State.push state in
        let x, state = State.fresh_var state in
        let contents, state = State.grab size state in

        if debug_parser ()
        then (
          Format.printf "%a = { " Var.print x;
          for i = 0 to size - 1 do
            Format.printf "%d = %a; " i Var.print (List.nth contents i)
          done;
          Format.printf "}@.");
        let imm = is_immutable instr infos pc in
        let desc, state = State.next_reserved_bits state in
        compile
          infos
          (pc + 2)
          state
          (Let (x, Block (254, Array.of_list contents, Unknown, imm, desc)) :: instrs)
    | GETFIELD0 ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %a[0]@." Var.print x Var.print y;
        Shape.State.propagate y 0 x;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Field (y, 0, Hints.field_type infos.hints pc)) :: instrs)
    | GETFIELD1 ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %a[1]@." Var.print x Var.print y;
        Shape.State.propagate y 1 x;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Field (y, 1, Hints.field_type infos.hints pc)) :: instrs)
    | GETFIELD2 ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %a[2]@." Var.print x Var.print y;
        Shape.State.propagate y 2 x;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Field (y, 2, Hints.field_type infos.hints pc)) :: instrs)
    | GETFIELD3 ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %a[3]@." Var.print x Var.print y;
        Shape.State.propagate y 3 x;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Field (y, 3, Hints.field_type infos.hints pc)) :: instrs)
    | GETFIELD ->
        let y = State.accu state in
        let n = getu code (pc + 1) in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %a[%d]@." Var.print x Var.print y n;
        Shape.State.propagate y n x;
        compile
          infos
          (pc + 2)
          state
          (Let (x, Field (y, n, Hints.field_type infos.hints pc)) :: instrs)
    | GETFLOATFIELD ->
        let y = State.accu state in
        let n = getu code (pc + 1) in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = FLOAT{%a[%d]}@." Var.print x Var.print y n;
        compile infos (pc + 2) state (Let (x, Field (y, n, Float)) :: instrs)
    | SETFIELD0 ->
        let y = State.accu state in
        let z = State.peek 0 state in

        if debug_parser () then Format.printf "%a[0] = %a@." Var.print y Var.print z;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, const 0) :: Set_field (y, 0, Non_float, z) :: instrs)
    | SETFIELD1 ->
        let y = State.accu state in
        let z = State.peek 0 state in

        if debug_parser () then Format.printf "%a[1] = %a@." Var.print y Var.print z;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, const 0) :: Set_field (y, 1, Non_float, z) :: instrs)
    | SETFIELD2 ->
        let y = State.accu state in
        let z = State.peek 0 state in

        if debug_parser () then Format.printf "%a[2] = %a@." Var.print y Var.print z;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, const 0) :: Set_field (y, 2, Non_float, z) :: instrs)
    | SETFIELD3 ->
        let y = State.accu state in
        let z = State.peek 0 state in

        if debug_parser () then Format.printf "%a[3] = %a@." Var.print y Var.print z;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, const 0) :: Set_field (y, 3, Non_float, z) :: instrs)
    | SETFIELD ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let n = getu code (pc + 1) in

        if debug_parser () then Format.printf "%a[%d] = %a@." Var.print y n Var.print z;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile
          infos
          (pc + 2)
          (State.pop 1 state)
          (Let (x, const 0) :: Set_field (y, n, Non_float, z) :: instrs)
    | SETFLOATFIELD ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let n = getu code (pc + 1) in

        if debug_parser ()
        then Format.printf "FLOAT{%a[%d]} = %a@." Var.print y n Var.print z;
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile
          infos
          (pc + 2)
          (State.pop 1 state)
          (Let (x, const 0) :: Set_field (y, n, Float, z) :: instrs)
    | VECTLENGTH ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %a.length@." Var.print x Var.print y;
        let kind =
          match Hints.find_opt infos.hints pc with
          | Some (Hint_arraylength kind) -> kind
          | _ -> Generic
        in
        compile infos (pc + 1) state (Let (x, Prim (Vectlength kind, [ Pv y ])) :: instrs)
    | GETVECTITEM ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a[%a]@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Array_get (Hints.field_type infos.hints pc), [ Pv y; Pv z ]))
          :: instrs)
    | SETVECTITEM ->
        if debug_parser ()
        then
          Format.printf
            "%a[%a] = %a@."
            Var.print
            (State.accu state)
            Var.print
            (State.peek 0 state)
            Var.print
            (State.peek 1 state);
        let instrs =
          Array_set (State.accu state, State.peek 0 state, State.peek 1 state) :: instrs
        in
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile infos (pc + 1) (State.pop 2 state) (Let (x, const 0) :: instrs)
    | GETSTRINGCHAR ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a[%a]@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("caml_string_unsafe_get", None), [ Pv y; Pv z ]))
          :: instrs)
    | GETBYTESCHAR ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a[%a]@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("caml_bytes_unsafe_get", None), [ Pv y; Pv z ]))
          :: instrs)
    | SETBYTESCHAR ->
        if debug_parser ()
        then
          Format.printf
            "%a[%a] = %a@."
            Var.print
            (State.accu state)
            Var.print
            (State.peek 0 state)
            Var.print
            (State.peek 1 state);
        let x = State.accu state in
        let y = State.peek 0 state in
        let z = State.peek 1 state in
        let t, state = State.fresh_var state in
        let instrs =
          Let (t, Prim (Extern ("caml_bytes_unsafe_set", None), [ Pv x; Pv y; Pv z ]))
          :: instrs
        in
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = 0@." Var.print x;
        compile infos (pc + 1) (State.pop 2 state) (Let (x, const 0) :: instrs)
    | BRANCH ->
        let offset = gets code (pc + 1) in
        if debug_parser () then Format.printf "... (branch)@.";
        instrs, Branch (pc + offset + 1, []), state
    | BRANCHIF ->
        let offset = gets code (pc + 1) in
        let x = State.accu state in
        instrs, Cond (x, (pc + offset + 1, []), (pc + 2, [])), state
    | BRANCHIFNOT ->
        let offset = gets code (pc + 1) in
        let x = State.accu state in
        instrs, Cond (x, (pc + 2, []), (pc + offset + 1, [])), state
    | SWITCH -> (
        if debug_parser () then Format.printf "switch ...@.";
        let sz = getu code (pc + 1) in
        let x = State.accu state in
        let isize = sz land 0XFFFF in
        let bsize = sz lsr 16 in
        let base = pc + 2 in
        let it = Array.init isize ~f:(fun i -> base + gets code (base + i)) in
        let bt = Array.init bsize ~f:(fun i -> base + gets code (base + isize + i)) in
        Array.iter it ~f:(fun pc' ->
            compile_block infos.blocks infos.joins infos.hints infos.debug code pc' state);
        Array.iter bt ~f:(fun pc' ->
            compile_block infos.blocks infos.joins infos.hints infos.debug code pc' state);
        match isize, bsize with
        | _, 0 -> instrs, Switch (x, Array.map it ~f:(fun pc -> pc, [])), state
        | 0, _ ->
            let x_tag = Var.fresh () in
            let instrs =
              Let (x_tag, Prim (Extern ("%direct_obj_tag", None), [ Pv x ])) :: instrs
            in
            instrs, Switch (x_tag, Array.map bt ~f:(fun pc -> pc, [])), state
        | _, _ ->
            let isint_branch = pc + 1 in
            let isblock_branch = pc + 2 in
            let () =
              Addr.Hashtbl.replace tagged_blocks isint_branch state;
              let i_args = State.stack_vars state in
              Addr.Hashtbl.replace
                compiled_blocks
                isint_branch
                ( None
                , []
                , Switch
                    ( x
                    , Array.map it ~f:(fun pc ->
                          pc, if Addr.Set.mem pc infos.joins then i_args else []) ) )
            in
            let () =
              Addr.Hashtbl.replace tagged_blocks isblock_branch state;
              let x_tag = Var.fresh () in
              let b_args = State.stack_vars state in
              let instrs =
                [ Let (x_tag, Prim (Extern ("%direct_obj_tag", None), [ Pv x ])) ]
              in
              Addr.Hashtbl.replace
                compiled_blocks
                isblock_branch
                ( None
                , instrs
                , Switch
                    ( x_tag
                    , Array.map bt ~f:(fun pc ->
                          pc, if Addr.Set.mem pc infos.joins then b_args else []) ) )
            in
            let isint_var = Var.fresh () in
            (* A switch on both constant and non-constant constructors
               is a match on a value of a variant type *)
            let instrs =
              Let (isint_var, Prim (IsInt { variant_only = true }, [ Pv x ])) :: instrs
            in
            instrs, Cond (isint_var, (isint_branch, []), (isblock_branch, [])), state)
    | BOOLNOT ->
        let y = State.accu state in
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = !%a@." Var.print x Var.print y;
        compile infos (pc + 1) state (Let (x, Prim (Not, [ Pv y ])) :: instrs)
    | PUSHTRAP ->
        (* We insert an intermediate block that binds the handler's
           context, so that it is also in the scope of the body. Then,
           when a mutable variable is assigned in the body, we can
           update this context. *)
        let interm_addr = pc + 1 in
        let handler_ctx_state = State.start_block interm_addr state in
        let body_addr = pc + 2 in
        let handler_addr = pc + 1 + gets code (pc + 1) in
        let x, handler_state = State.fresh_var handler_ctx_state in

        Addr.Hashtbl.replace tagged_blocks interm_addr state;
        Addr.Hashtbl.replace
          compiled_blocks
          interm_addr
          (Some handler_ctx_state, [], Pushtrap ((body_addr, []), x, (handler_addr, [])));
        compile_block
          infos.blocks
          infos.joins
          infos.hints
          infos.debug
          code
          handler_addr
          handler_state;
        compile_block
          infos.blocks
          infos.joins
          infos.hints
          infos.debug
          code
          body_addr
          { (State.push_handler handler_ctx_state) with
            State.stack =
              (* See interp.c *)
              State.Dummy "pushtrap(pc)"
              :: State.Dummy "pushtrap(sp_off)"
              :: State.Dummy "pushtrap(env)"
              :: State.Dummy "pushtrap(extra_args)"
              :: state.State.stack
          };
        instrs, Branch (interm_addr, State.stack_vars state), state
    | POPTRAP ->
        let addr = pc + 1 in
        compile_block
          infos.blocks
          infos.joins
          infos.hints
          infos.debug
          code
          addr
          (State.pop 4 (State.pop_handler state));
        instrs, Poptrap (addr, []), state
    | RERAISE | RAISE_NOTRACE | RAISE ->
        let kind =
          match instr.Instr.code with
          | RERAISE -> `Reraise
          | RAISE_NOTRACE -> `Notrace
          | RAISE -> `Normal
          | _ -> assert false
        in
        if debug_parser () then Format.printf "throw(%a)@." Var.print (State.accu state);
        instrs, Raise (State.accu state, kind), state
    | CHECK_SIGNALS -> compile infos (pc + 1) state instrs
    | C_CALL1 ->
        let prim = primitive_name state (getu code (pc + 1)) in
        let hint = Hints.find_ccall_opt infos.hints pc in
        let noop =
          match prim, Config.target () with
          | "%identity", _ -> true
          | "caml_ensure_stack_capacity", _ -> true
          | "caml_process_pending_actions_with_root", _ -> true
          | "caml_array_of_iarray", _ -> true
          | "caml_iarray_of_array", _ -> true
          | "caml_make_array", `JavaScript -> true
          | "caml_array_of_uniform_array", `JavaScript -> true
          | "caml_js_from_float", `JavaScript -> true
          | "caml_js_from_int32", `JavaScript -> true
          | "caml_js_from_nativeint", `JavaScript -> true
          | "caml_js_to_float", `JavaScript -> true
          | _ -> false
        in
        if noop
        then (* This is a no-op *)
          compile infos (pc + 2) state instrs
        else
          let y = State.accu state in
          let x, state = State.fresh_var state in
          if debug_parser ()
          then Format.printf "%a = ccall \"%s\" (%a)@." Var.print x prim Var.print y;
          compile
            infos
            (pc + 2)
            state
            (let prim, args = Hints.extern hint prim [ Pv y ] in
             Let (x, Prim (prim, args)) :: instrs)
    | C_CALL2 ->
        let prim = primitive_name state (getu code (pc + 1)) in
        let hint = Hints.find_ccall_opt infos.hints pc in
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = ccall \"%s\" (%a, %a)@."
            Var.print
            x
            prim
            Var.print
            y
            Var.print
            z;
        let prim, args = Hints.extern hint prim [ Pv y; Pv z ] in
        compile infos (pc + 2) (State.pop 1 state) (Let (x, Prim (prim, args)) :: instrs)
    | C_CALL3 ->
        let prim = primitive_name state (getu code (pc + 1)) in
        let hint = Hints.find_ccall_opt infos.hints pc in
        let y = State.accu state in
        let z = State.peek 0 state in
        let t = State.peek 1 state in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = ccall \"%s\" (%a, %a, %a)@."
            Var.print
            x
            prim
            Var.print
            y
            Var.print
            z
            Var.print
            t;
        let prim, args = Hints.extern hint prim [ Pv y; Pv z; Pv t ] in
        compile infos (pc + 2) (State.pop 2 state) (Let (x, Prim (prim, args)) :: instrs)
    | C_CALL4 ->
        let nargs = 4 in
        let prim = primitive_name state (getu code (pc + 1)) in
        let hint = Hints.find_ccall_opt infos.hints pc in
        let state = State.push state in
        let x, state = State.fresh_var state in
        let args, state = State.grab nargs state in

        if debug_parser ()
        then (
          Format.printf "%a = ccall \"%s\" (" Var.print x prim;
          for i = 0 to nargs - 1 do
            if i > 0 then Format.printf ", ";
            Format.printf "%a" Var.print (List.nth args i)
          done;
          Format.printf ")@.");
        compile
          infos
          (pc + 2)
          state
          (let prim, args = Hints.extern hint prim (List.map args ~f:(fun x -> Pv x)) in
           Let (x, Prim (prim, args)) :: instrs)
    | C_CALL5 ->
        let nargs = 5 in
        let prim = primitive_name state (getu code (pc + 1)) in
        let hint = Hints.find_ccall_opt infos.hints pc in
        let state = State.push state in
        let x, state = State.fresh_var state in
        let args, state = State.grab nargs state in

        if debug_parser ()
        then (
          Format.printf "%a = ccall \"%s\" (" Var.print x prim;
          for i = 0 to nargs - 1 do
            if i > 0 then Format.printf ", ";
            Format.printf "%a" Var.print (List.nth args i)
          done;
          Format.printf ")@.");
        compile
          infos
          (pc + 2)
          state
          (let prim, args = Hints.extern hint prim (List.map args ~f:(fun x -> Pv x)) in
           Let (x, Prim (prim, args)) :: instrs)
    | C_CALLN ->
        let nargs = getu code (pc + 1) in
        let prim = primitive_name state (getu code (pc + 2)) in
        let hint = Hints.find_ccall_opt infos.hints pc in
        let state = State.push state in
        let x, state = State.fresh_var state in
        let args, state = State.grab nargs state in

        if debug_parser ()
        then (
          Format.printf "%a = ccall \"%s\" (" Var.print x prim;
          for i = 0 to nargs - 1 do
            if i > 0 then Format.printf ", ";
            Format.printf "%a" Var.print (List.nth args i)
          done;
          Format.printf ")@.");
        compile
          infos
          (pc + 3)
          state
          (let prim, args = Hints.extern hint prim (List.map args ~f:(fun x -> Pv x)) in
           Let (x, Prim (prim, args)) :: instrs)
    | (CONST0 | CONST1 | CONST2 | CONST3) as cc ->
        let x, state = State.fresh_var state in
        let n =
          match cc with
          | CONST0 -> 0
          | CONST1 -> 1
          | CONST2 -> 2
          | CONST3 -> 3
          | _ -> assert false
        in

        if debug_parser () then Format.printf "%a = %d@." Var.print x n;
        compile infos (pc + 1) state (Let (x, const n) :: instrs)
    | CONSTINT ->
        let n = gets32 code (pc + 1) in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %ld@." Var.print x n;
        compile infos (pc + 2) state (Let (x, const32 n) :: instrs)
    | (PUSHCONST0 | PUSHCONST1 | PUSHCONST2 | PUSHCONST3) as cc ->
        let state = State.push state in
        let x, state = State.fresh_var state in
        let n =
          match cc with
          | PUSHCONST0 -> 0
          | PUSHCONST1 -> 1
          | PUSHCONST2 -> 2
          | PUSHCONST3 -> 3
          | _ -> assert false
        in

        if debug_parser () then Format.printf "%a = %d@." Var.print x n;
        compile infos (pc + 1) state (Let (x, const n) :: instrs)
    | PUSHCONSTINT ->
        let state = State.push state in
        let n = gets32 code (pc + 1) in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = %ld@." Var.print x n;
        compile infos (pc + 2) state (Let (x, const32 n) :: instrs)
    | NEGINT ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = -%a@." Var.print x Var.print y;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Prim (Extern ("%int_neg", None), [ Pv y ])) :: instrs)
    | ADDINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a + %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_add", None), [ Pv y; Pv z ])) :: instrs)
    | SUBINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a - %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_sub", None), [ Pv y; Pv z ])) :: instrs)
    | MULINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a * %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_mul", None), [ Pv y; Pv z ])) :: instrs)
    | DIVINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a / %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_div", None), [ Pv y; Pv z ])) :: instrs)
    | MODINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a %% %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_mod", None), [ Pv y; Pv z ])) :: instrs)
    | ANDINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a & %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_and", None), [ Pv y; Pv z ])) :: instrs)
    | ORINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a | %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_or", None), [ Pv y; Pv z ])) :: instrs)
    | XORINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a ^ %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_xor", None), [ Pv y; Pv z ])) :: instrs)
    | LSLINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a << %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_lsl", None), [ Pv y; Pv z ])) :: instrs)
    | LSRINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a >>> %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_lsr", None), [ Pv y; Pv z ])) :: instrs)
    | ASRINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = %a >> %a@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Extern ("%int_asr", None), [ Pv y; Pv z ])) :: instrs)
    | EQ ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = mk_bool(%a == %a)@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let
             ( x
             , Prim
                 ( Eq { int_only = Hints.find_int_equality_test infos.hints pc }
                 , [ Pv y; Pv z ] ) )
          :: instrs)
    | NEQ ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = mk_bool(%a != %a)@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let
             ( x
             , Prim
                 ( Neq { int_only = Hints.find_int_equality_test infos.hints pc }
                 , [ Pv y; Pv z ] ) )
          :: instrs)
    | LTINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf
            "%a = mk_bool(%a < %a)@."
            Var.print
            x
            Var.print
            y
            Var.print
            (State.peek 0 state);
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Lt, [ Pv y; Pv z ])) :: instrs)
    | LEINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = mk_bool(%a <= %a)@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Le, [ Pv y; Pv z ])) :: instrs)
    | GTINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = mk_bool(%a > %a)@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Lt, [ Pv z; Pv y ])) :: instrs)
    | GEINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = mk_bool(%a >= %a)@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Le, [ Pv z; Pv y ])) :: instrs)
    | OFFSETINT ->
        let n = gets32 code (pc + 1) in
        let y = State.accu state in
        let z, state = State.fresh_var state in
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "%a = %a + %ld@." Var.print x Var.print y n;
        compile
          infos
          (pc + 2)
          state
          (Let (x, Prim (Extern ("%int_add", None), [ Pv y; Pv z ]))
          :: Let (z, const32 n)
          :: instrs)
    | OFFSETREF ->
        let n = gets code (pc + 1) in
        let x = State.accu state in

        if debug_parser () then Format.printf "%a += %d@." Var.print x n;
        let instrs = Offset_ref (x, n) :: instrs in
        let x, state = State.fresh_var state in
        if debug_parser () then Format.printf "x = 0@.";
        compile infos (pc + 2) state (Let (x, const 0) :: instrs)
    | ISINT ->
        let y = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser () then Format.printf "%a = !%a@." Var.print x Var.print y;
        let variant_only = Hints.find_variant infos.hints pc in
        compile
          infos
          (pc + 1)
          state
          (Let (x, Prim (IsInt { variant_only }, [ Pv y ])) :: instrs)
    | BEQ ->
        let n = gets32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let
            ( y
            , Prim (Eq { int_only = false }, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])
            )
          :: instrs
        , Cond (y, (pc + offset + 2, []), (pc + 3, []))
        , state )
    | BNEQ ->
        let n = gets32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let
            ( y
            , Prim (Eq { int_only = false }, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])
            )
          :: instrs
        , Cond (y, (pc + 3, []), (pc + offset + 2, []))
        , state )
    | BLTINT ->
        let n = gets32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let (y, Prim (Lt, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])) :: instrs
        , Cond (y, (pc + offset + 2, []), (pc + 3, []))
        , state )
    | BLEINT ->
        let n = gets32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let (y, Prim (Le, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])) :: instrs
        , Cond (y, (pc + offset + 2, []), (pc + 3, []))
        , state )
    | BGTINT ->
        let n = gets32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let (y, Prim (Le, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])) :: instrs
        , Cond (y, (pc + 3, []), (pc + offset + 2, []))
        , state )
    | BGEINT ->
        let n = gets32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let (y, Prim (Lt, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])) :: instrs
        , Cond (y, (pc + 3, []), (pc + offset + 2, []))
        , state )
    | BULTINT ->
        let n = getu32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in

        ( Let (y, Prim (Ult, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])) :: instrs
        , Cond (y, (pc + offset + 2, []), (pc + 3, []))
        , state )
    | BUGEINT ->
        let n = getu32 code (pc + 1) in
        let offset = gets code (pc + 2) in
        let x = State.accu state in
        let y = Var.fresh () in
        ( Let (y, Prim (Ult, [ Pc (Int (Targetint.of_int32_exn n)); Pv x ])) :: instrs
        , Cond (y, (pc + 3, []), (pc + offset + 2, []))
        , state )
    | ULTINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf
            "%a = mk_bool(%a <= %a) (unsigned)@."
            Var.print
            x
            Var.print
            y
            Var.print
            z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Ult, [ Pv y; Pv z ])) :: instrs)
    | UGEINT ->
        let y = State.accu state in
        let z = State.peek 0 state in
        let x, state = State.fresh_var state in
        let lt = Var.fresh () in
        if debug_parser ()
        then Format.printf "%a = mk_bool(%a >= %a)@." Var.print x Var.print y Var.print z;
        compile
          infos
          (pc + 1)
          (State.pop 1 state)
          (Let (x, Prim (Not, [ Pv lt ]))
          :: Let (lt, Prim (Ult, [ Pv y; Pv z ]))
          :: instrs)
    | GETPUBMET ->
        let n = gets32 code (pc + 1) in
        let obj = State.accu state in
        let state = State.push state in
        let cache_id = Var.fresh_n "cache_id" in
        state.globals.cache_ids <- cache_id :: state.globals.cache_ids;
        let m, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = caml_get_cached_method(%a, %ld)@."
            Var.print
            m
            Var.print
            obj
            n;
        compile
          infos
          (pc + 3)
          state
          (Let
             ( m
             , Prim
                 ( Extern ("caml_get_cached_method", None)
                 , [ Pv obj; Pc (Int (Targetint.of_int32_exn n)); Pv cache_id ] ) )
          :: instrs)
    | GETDYNMET ->
        let tag = State.accu state in
        let obj = State.peek 0 state in
        let m, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf
            "%a = caml_get_public_method(%a, %a)@."
            Var.print
            m
            Var.print
            obj
            Var.print
            tag;
        compile
          infos
          (pc + 1)
          state
          (Let (m, Prim (Extern ("caml_get_public_method", None), [ Pv obj; Pv tag ]))
          :: instrs)
    | GETMETHOD ->
        let lab = State.accu state in
        let obj = State.peek 0 state in
        let meths, state = State.fresh_var state in
        let m, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = lookup(%a, %a)@." Var.print m Var.print obj Var.print lab;
        compile
          infos
          (pc + 1)
          state
          (Let (m, Prim (Array_get Non_float, [ Pv meths; Pv lab ]))
          :: Let (meths, Field (obj, 0, Non_float))
          :: instrs)
    | STOP -> instrs, Stop, state
    | RESUME ->
        let state, prelude, stack, func, arg, tail = read_resume_args state in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = resume(%a, %a, %a)@."
            Var.print
            x
            Var.print
            stack
            Var.print
            func
            Var.print
            arg;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Prim (Extern ("%resume", None), [ Pv stack; Pv func; Pv arg; tail ]))
          :: List.rev_append prelude instrs)
    | RESUMETERM ->
        let state, prelude, stack, func, arg, tail = read_resume_args state in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "return resume(%a, %a, %a)@."
            Var.print
            stack
            Var.print
            func
            Var.print
            arg;
        ( Let (x, Prim (Extern ("%resume", None), [ Pv stack; Pv func; Pv arg; tail ]))
          :: List.rev_append prelude instrs
        , Return x
        , state )
    | CONTINUE ->
        let state, prelude, stack, args, tail = read_cont state ~nargs:1 in
        let value = args.(0) in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = continue(%a, %a)@."
            Var.print
            x
            Var.print
            stack
            Var.print
            value;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Prim (Extern ("%continue", None), [ Pv stack; Pv value; tail ]))
          :: List.rev_append prelude instrs)
    | CONTINUETERM ->
        let state, prelude, stack, args, tail = read_cont state ~nargs:1 in
        let value = args.(0) in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then Format.printf "return continue(%a, %a)@." Var.print stack Var.print value;
        ( Let (x, Prim (Extern ("%continue", None), [ Pv stack; Pv value; tail ]))
          :: List.rev_append prelude instrs
        , Return x
        , state )
    | DISCONTINUE ->
        let state, prelude, stack, args, tail = read_cont state ~nargs:1 in
        let exn = args.(0) in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = discontinue(%a, %a)@."
            Var.print
            x
            Var.print
            stack
            Var.print
            exn;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Prim (Extern ("%discontinue", None), [ Pv stack; Pv exn; tail ]))
          :: List.rev_append prelude instrs)
    | DISCONTINUETERM ->
        let state, prelude, stack, args, tail = read_cont state ~nargs:1 in
        let exn = args.(0) in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then Format.printf "return discontinue(%a, %a)@." Var.print stack Var.print exn;
        ( Let (x, Prim (Extern ("%discontinue", None), [ Pv stack; Pv exn; tail ]))
          :: List.rev_append prelude instrs
        , Return x
        , state )
    | DISCONTINUE_WITH_BACKTRACE ->
        let state, prelude, stack, args, tail = read_cont state ~nargs:2 in
        let exn = args.(0) in
        let bt = args.(1) in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "%a = discontinue_with_backtrace(%a, %a, %a)@."
            Var.print
            x
            Var.print
            stack
            Var.print
            exn
            Var.print
            bt;
        compile
          infos
          (pc + 1)
          state
          (Let
             ( x
             , Prim
                 ( Extern ("%discontinue_with_backtrace", None)
                 , [ Pv stack; Pv exn; Pv bt; tail ] ) )
          :: List.rev_append prelude instrs)
    | DISCONTINUE_WITH_BACKTRACETERM ->
        let state, prelude, stack, args, tail = read_cont state ~nargs:2 in
        let exn = args.(0) in
        let bt = args.(1) in
        let x, state = State.fresh_var state in
        if debug_parser ()
        then
          Format.printf
            "return discontinue_with_backtrace(%a, %a, %a)@."
            Var.print
            stack
            Var.print
            exn
            Var.print
            bt;
        ( Let
            ( x
            , Prim
                ( Extern ("%discontinue_with_backtrace", None)
                , [ Pv stack; Pv exn; Pv bt; tail ] ) )
          :: List.rev_append prelude instrs
        , Return x
        , state )
    | PERFORM ->
        let eff = State.accu state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "%a = perform(%a)@." Var.print x Var.print eff;
        compile
          infos
          (pc + 1)
          state
          (Let (x, Prim (Extern ("%perform", None), [ Pv eff ])) :: instrs)
    | REPERFORMTERM ->
        let eff = State.accu state in
        let stack = State.peek 0 state in
        let tail, state =
          if Ocaml_version.compare Ocaml_version.current [ 5; 6 ] >= 0
          then Pc (Int (Targetint.of_int_exn 0)), State.pop 1 state
          else
            let tail = State.peek 1 state in
            Pv tail, State.pop 2 state
        in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then Format.printf "return reperform(%a, %a)@." Var.print eff Var.print stack;
        ( Let (x, Prim (Extern ("%reperform", None), [ Pv eff; Pv stack; tail ])) :: instrs
        , Return x
        , state )
    | WITH_STACK ->
        let valuec = State.accu state in
        let exnc = State.peek 0 state in
        let effc = State.peek 1 state in
        let f = State.peek 2 state in
        let arg = State.peek 3 state in
        let state = State.pop 4 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf
            "%a = with_stack(%a, %a, %a, %a, %a)@."
            Var.print
            x
            Var.print
            valuec
            Var.print
            exnc
            Var.print
            effc
            Var.print
            f
            Var.print
            arg;
        compile
          infos
          (pc + 1)
          state
          (Let
             ( x
             , Prim
                 ( Extern ("%with_stack", None)
                 , [ Pv valuec; Pv exnc; Pv effc; Pv f; Pv arg ] ) )
          :: instrs)
    | NEXT_RESERVED_BITS ->
        let bits = getu code (pc + 1) in
        if debug_parser () then Format.printf "NEXT_RESERVED_BITS(%x)@." bits;
        compile infos (pc + 2) (State.set_reserved state (Block_desc.of_int bits)) instrs
    | WITH_STACK_PREEMPTIBLE ->
        let valuec = State.accu state in
        let exnc = State.peek 0 state in
        let effc = State.peek 1 state in
        let tickc = State.peek 2 state in
        let f = State.peek 3 state in
        let arg = State.peek 4 state in
        let state = State.pop 5 state in
        let x, state = State.fresh_var state in

        if debug_parser ()
        then
          Format.printf
            "%a = with_stack_preemptible(%a, %a, %a, %a, %a, %a)@."
            Var.print
            x
            Var.print
            valuec
            Var.print
            exnc
            Var.print
            effc
            Var.print
            tickc
            Var.print
            f
            Var.print
            arg;
        compile
          infos
          (pc + 1)
          state
          (Let
             ( x
             , Prim
                 ( Extern ("%with_stack_preemptible", None)
                 , [ Pv valuec; Pv exnc; Pv effc; Pv tickc; Pv f; Pv arg ] ) )
          :: instrs)
    | EVENT | BREAK | FIRST_UNIMPLEMENTED_OP -> assert false)

(****)

type one =
  { code : Code.program
  ; cmis : StringSet.t
  ; debug : Debug.summary
  }

let parse_bytecode code globals hints debug_data =
  let immutable = Code.Var.Hashtbl.create 0 in
  let state = State.initial globals immutable in
  Code.Var.reset ();
  let blocks', joins = Blocks.analyse code in
  Shape.State.reset ();
  let p =
    if not (Blocks.is_empty blocks')
    then (
      let start = 0 in

      compile_block blocks' joins hints debug_data code start state;
      let blocks =
        Addr.Map.of_seq
          (Seq.map
             (fun (pc, (state, instr, last)) ->
               let instr =
                 List.map_sharing instr ~f:(function
                   | Let (x, Block (tag, args, k, Maybe_mutable, d))
                     when Code.Var.Hashtbl.mem immutable x ->
                       Let (x, Block (tag, args, k, Immutable, d))
                   | x -> x)
               in
               ( pc
               , { params =
                     (match state with
                     | Some state -> State.stack_vars state
                     | None -> [])
                 ; body = instr
                 ; branch = last
                 } ))
             (Addr.Hashtbl.to_seq compiled_blocks))
      in
      let free_pc = (Addr.Map.max_binding blocks |> fst) + 1 in
      { start; blocks; free_pc })
    else Code.empty
  in
  Addr.Hashtbl.reset compiled_blocks;
  Addr.Hashtbl.reset tagged_blocks;
  let p = Code.compact p in
  let body =
    List.fold_left globals.cache_ids ~init:[] ~f:(fun body cache_id ->
        Let (cache_id, Prim (Extern ("caml_oo_cache_id", None), [])) :: body)
  in
  Code.prepend p body

module Toc : sig
  type t

  val read : in_channel -> t

  val seek_section : t -> in_channel -> string -> int

  val read_code : t -> in_channel -> string

  val read_data : t -> in_channel -> Obj.t array

  val read_crcs : t -> in_channel -> Ocaml_compiler.Import_info.t list

  val read_block_descs : t -> in_channel -> Obj.t option

  val read_prim : t -> in_channel -> string

  val read_symb : t -> in_channel -> Ocaml_compiler.Symtable.GlobalMap.t
end = struct
  type t = (string * int) list

  let seek_section toc ic name =
    let rec seek_sec curr_ofs = function
      | [] -> raise Not_found
      | (n, len) :: rem ->
          if String.equal n name
          then (
            seek_in ic (curr_ofs - len);
            len)
          else seek_sec (curr_ofs - len) rem
    in
    seek_sec (in_channel_length ic - 16 - (8 * List.length toc)) toc

  let read ic =
    let pos_trailer = in_channel_length ic - 16 in
    seek_in ic pos_trailer;
    let num_sections = input_binary_int ic in
    seek_in ic (pos_trailer - (8 * num_sections));
    let section_table = ref [] in
    for _i = 1 to num_sections do
      let name = really_input_string ic 4 in
      let len = input_binary_int ic in
      section_table := (name, len) :: !section_table
    done;
    !section_table

  let read_code toc ic =
    let code_size = seek_section toc ic "CODE" in
    really_input_string ic code_size

  let read_data toc ic =
    ignore (seek_section toc ic "DATA");
    let init_data : Obj.t array = input_value ic in
    init_data

  let read_symb toc ic =
    ignore (seek_section toc ic "SYMB");
    let orig_symbols : Ocaml_compiler.Symtable.GlobalMap.t = input_value ic in
    orig_symbols

  (* Introcaml: the block descriptors of the program, marshaled as an
     [Introspect.Desc.t list] *)
  let read_block_descs toc ic =
    match seek_section toc ic "BDSC" with
    | exception Not_found -> None
    | _ -> Some (input_value ic)

  let read_crcs toc ic =
    ignore (seek_section toc ic "CRCS");
    let orig_crcs : Ocaml_compiler.Import_info.table = input_value ic in
    Ocaml_compiler.Import_info.to_list orig_crcs

  let read_prim toc ic =
    let prim_size = seek_section toc ic "PRIM" in
    let prim = really_input_string ic prim_size in
    prim
end

let read_primitives toc ic =
  let prim = Toc.read_prim toc ic in
  assert (Char.equal (String.get prim (String.length prim - 1)) '\000');
  String.split_on_char ~sep:'\000' (String.sub prim ~pos:0 ~len:(String.length prim - 1))

let read_crcs ic =
  let toc = Toc.read ic in
  Toc.read_crcs toc ic

type bytesections =
  { symb : Ocaml_compiler.Symtable.GlobalMap.t
  ; crcs : Ocaml_compiler.Import_info.table
  ; prim : string list
  ; dlpt : string list
  }
[@@ocaml.warning "-unused-field"]

type link_info =
  { sections : bytesections
  ; symbols : (Global_name.t * int) array
  ; prim_count : int
  ; aliases : (string * string) list
  }
[@@ocaml.warning "-unused-field"]

(* Introcaml: make the block descriptors available to [Introspect] at
   runtime (JavaScript only; there is no introspection support in Wasm) *)
let emit_block_descs descs body =
  match descs, Config.target () with
  | Some descs, `JavaScript when Obj.is_block descs && Config.Flag.introspection () ->
      let c = Var.fresh_n "block_descs" in
      (* The descriptors' own blocks do not need descriptors *)
      Let (c, Constant (Constants.parse ~with_desc:false descs))
      :: Let (Var.fresh (), Prim (Extern ("caml_register_block_descs", None), [ Pv c ]))
      :: body
  | (Some _ | None), (`JavaScript | `Wasm) -> body

let emit_link_info ~symbols ~primitives ~crcs ~num_globals body =
  let primitives =
    (* Add the externals translated by jsoo directly (in generate.ml) *)
    StringSet.union (Primitive.get_external ()) (StringSet.of_list primitives)
    |> StringSet.elements
  in
  let symbols_array =
    Ocaml_compiler.Symtable.GlobalMap.fold (fun gn p acc -> (gn, p) :: acc) symbols []
    |> Array.of_list
  in

  let sections =
    { symb = symbols
    ; crcs = Ocaml_compiler.Import_info.of_list crcs
    ; prim = primitives
    ; dlpt = []
    }
  in
  let aliases = Primitive.aliases () in
  let info =
    { sections; symbols = symbols_array; prim_count = List.length primitives; aliases }
  in
  let body =
    match Config.target () with
    | `JavaScript -> body
    | `Wasm ->
        Let
          ( Var.fresh ()
          , Prim
              ( Extern ("caml_realloc_global", None)
              , [ Pc (Int (Targetint.of_int_exn num_globals)) ] ) )
        :: body
  in
  let c = Var.fresh () in
  Let (c, Constant (Constants.parse (Obj.repr info)))
  :: Let (Var.fresh (), Prim (Extern ("caml_set_link_info", None), [ Pv c ]))
  :: body

let from_exe
    ?(includes = [])
    ~linkall
    ~link_info
    ~include_cmis
    ?exported_unit
    ?(debug = false)
    ic =
  let debug_data = Debug.create ~include_cmis debug in
  let hints = Hints.create () in
  let toc = Toc.read ic in
  let primitives = read_primitives toc ic in
  let primitive_table = Array.of_list primitives in
  let code = Toc.read_code toc ic in
  let init_data = Toc.read_data toc ic in
  let init_data = Array.map ~f:Constants.parse init_data in
  let orig_symbols = Toc.read_symb toc ic in
  let orig_crcs = Toc.read_crcs toc ic in
  let block_descs = Toc.read_block_descs toc ic in
  let keep =
    match exported_unit with
    | None -> fun _ -> true
    | Some exported_unit ->
        let keeps =
          let t = String.Hashtbl.create 17 in
          List.iter ~f:(fun (_, s) -> String.Hashtbl.add t s ()) predefined_exceptions;
          List.iter
            ~f:(fun s -> String.Hashtbl.add t s ())
            [ "Outcometree"; "Topdirs"; "Toploop" ];
          List.iter exported_unit ~f:(fun s -> String.Hashtbl.add t s ());
          t
        in
        String.Hashtbl.mem keeps
  in
  let crcs =
    List.filter ~f:(fun info -> keep (Ocaml_compiler.Import_info.name info)) orig_crcs
  in
  let symbols =
    Ocaml_compiler.Symtable.GlobalMap.filter
      (function
        | Glob_predef _ -> true
        | Glob_compunit (Compunit name) -> keep name)
      orig_symbols
  in
  let t = Timer.make () in
  (if Debug.dbg_section_needed debug_data
   then
     try
       ignore (Toc.seek_section toc ic "DBUG");
       Debug.read debug_data ~crcs ~includes ic
     with Not_found ->
       if Debug.enabled debug_data || include_cmis
       then
         Warning.warn
           `Missing_debug_event
           "Program not linked with -g, original variable names and locations not \
            available.@.");
  if times () then Format.eprintf "    read debug events: %a@." Timer.print t;

  (try
     ignore (Toc.seek_section toc ic "HINT");
     Hints.read_section hints ic
   with Not_found -> ());

  let globals = make_globals (Array.length init_data) init_data primitive_table in
  if linkall
  then
    (* export globals *)
    Ocaml_compiler.Symtable.GlobalMap.iter symbols ~f:(fun gn n ->
        globals.named_value.(n) <- Some gn;
        globals.is_exported.(n) <- true);
  let p = parse_bytecode code globals hints debug_data in
  (* register predefined exception *)
  let body =
    List.fold_left predefined_exceptions ~init:[] ~f:(fun body (i, name) ->
        globals.named_value.(i) <- Some (Glob_predef (Predef name));
        globals.is_exported.(i) <- true;
        let body = register_global globals i body in
        globals.is_exported.(i) <- false;
        body)
  in
  let body =
    Array.fold_right_i globals.constants ~init:body ~f:(fun i _ l ->
        match globals.vars.(i) with
        | Some x when globals.is_const.(i) ->
            let l = register_global globals i l in
            Let (x, Constant globals.constants.(i)) :: l
        | _ -> l)
  in
  let body =
    if link_info
    then
      emit_link_info
        ~symbols
        ~primitives:(Array.to_list globals.primitives)
        ~crcs
        ~num_globals:(Array.length globals.vars)
        body
    else body
  in
  let body = emit_block_descs block_descs body in
  (* List interface files *)
  let is_module =
    let is_ident_char = function
      | 'A' .. 'Z' | 'a' .. 'z' | '_' | '\'' | '0' .. '9' -> true
      | _ -> false
    in
    let is_uppercase = function
      | 'A' .. 'Z' -> true
      | _ -> false
    in
    fun name ->
      try
        if String.length name = 0 then raise Exit;
        if not (is_uppercase name.[0]) then raise Exit;
        for i = 1 to String.length name - 1 do
          if not (is_ident_char name.[i]) then raise Exit
        done;
        true
      with Exit -> false
  in
  let cmis =
    if include_cmis
    then
      Ocaml_compiler.Symtable.GlobalMap.fold
        (fun id _num acc ->
          match id with
          | Global_name.Glob_compunit (Compunit name) ->
              if is_module name then StringSet.add name acc else acc
          | Glob_predef _ -> acc)
        symbols
        StringSet.empty
    else StringSet.empty
  in
  let cmis =
    match exported_unit with
    | None -> cmis
    | Some l ->
        if include_cmis
        then List.fold_left l ~init:cmis ~f:(fun acc s -> StringSet.add s acc)
        else cmis
  in
  let code = prepend p body in
  Code.invariant code;
  { code; cmis; debug = Debug.summarize debug_data }

(* As input: list of primitives + size of global table *)
let from_bytes ~prims ~debug (code : bytecode) =
  let debug_data = Debug.create ~include_cmis:false true in
  let hints = Hints.create () in
  let t = Timer.make () in
  if Debug.names debug_data
  then
    Array.iter debug ~f:(fun l ->
        Debug.read_unit_events
          ~paths:[]
          ~crcs:(String.Hashtbl.create 17)
          ~orig:0
          debug_data
          l);
  if times () then Format.eprintf "    read debug events: %a@." Timer.print t;
  let ident_table =
    let t = Int.Hashtbl.create 17 in
    if Debug.names debug_data
    then
      Ocaml_compiler.Symtable.GlobalMap.iter
        (Ocaml_compiler.Symtable.current_state ())
        ~f:(fun id pos' -> Int.Hashtbl.add t pos' id);
    t
  in
  let globals = make_globals 0 [||] prims in
  let p = parse_bytecode code globals hints debug_data in
  let gdata = Var.fresh_n "global_data" in
  let need_gdata = ref false in
  let find_name i =
    let value = (Meta.global_data ()).(i) in
    let tag = Obj.tag value in
    if tag = Obj.string_tag
    then Some (("cst_" ^ Obj.magic value : string), true)
    else
      match Int.Hashtbl.find ident_table i with
      | exception Not_found -> None
      | glob -> Some (Global_name.to_string glob, false)
  in
  let body =
    Array.fold_right_i globals.vars ~init:[] ~f:(fun i var l ->
        match var with
        | Some x when globals.is_const.(i) ->
            (if Debug.names debug_data
             then
               match find_name i with
               | None -> ()
               | Some (name, generated) -> Code.Var.set_name x ~generated name);
            need_gdata := true;
            Let (x, Field (gdata, i, Non_float)) :: l
        | _ -> l)
  in
  let body =
    if !need_gdata
    then Let (gdata, Prim (Extern ("caml_get_global_data", None), [])) :: body
    else body
  in
  prepend p body

let from_string ~prims ~debug (code : string) = from_bytes ~prims ~debug code

let normalize_bytecode code =
  match Ocaml_version.compare Ocaml_version.current [ 5; 2 ] < 0 with
  | true -> code
  | false ->
      (* Starting with OCaml 5.2, the toplevel no longer appends [RETURN 1] *)
      let { opcode; _ } = find RETURN in
      let len = String.length code in
      let b = Bytes.create (len + 8) in
      Bytes.blit_string ~src:code ~src_pos:0 ~dst:b ~dst_pos:0 ~len;
      Bytes.set_int32_le b len (Int32.of_int opcode);
      Bytes.set_int32_le b (len + 4) 1l;
      Bytes.to_string b

module Reloc = struct
  let gen_patch_int buff pos n =
    Bytes.set buff (pos + 0) (Char.unsafe_chr n);
    Bytes.set buff (pos + 1) (Char.unsafe_chr (n asr 8));
    Bytes.set buff (pos + 2) (Char.unsafe_chr (n asr 16));
    Bytes.set buff (pos + 3) (Char.unsafe_chr (n asr 24))

  type t =
    { mutable pos : int
    ; mutable constants : Code.constant list
    ; mutable step2_started : bool
    ; names : int Global_name.Hashtbl.t
    ; primitives : int String.Hashtbl.t
    }

  let create () =
    let constants = [] in
    { pos = List.length constants
    ; constants
    ; step2_started = false
    ; names = Global_name.Hashtbl.create 17
    ; primitives = String.Hashtbl.create 17
    }

  let constant_of_const x = Ocaml_compiler.Constant.of_const x
  [@@if ocaml_version < (5, 1, 0)]

  let constant_of_const x = Constants.parse x [@@if ocaml_version >= (5, 1, 0)]

  (* We currently rely on constants to be relocated before globals. *)
  let step1 t compunit code =
    if t.step2_started then assert false;
    let open Cmo_format in
    List.iter compunit.cu_primitives ~f:(fun name ->
        String.Hashtbl.add t.primitives name (String.Hashtbl.length t.primitives));
    let slot_for_literal sc =
      t.constants <- constant_of_const sc :: t.constants;
      let pos = t.pos in
      t.pos <- succ t.pos;
      pos
    in
    let num_of_prim name =
      try String.Hashtbl.find t.primitives name
      with Not_found ->
        let i = String.Hashtbl.length t.primitives in
        String.Hashtbl.add t.primitives name i;
        i
    in
    List.iter compunit.cu_reloc ~f:(function
      | Reloc_literal sc, pos -> gen_patch_int code pos (slot_for_literal sc)
      | Reloc_primitive name, pos -> gen_patch_int code pos (num_of_prim name)
      | _ -> ())

  let step2 t compunit code =
    t.step2_started <- true;
    let open Cmo_format in
    let next gn =
      try Global_name.Hashtbl.find t.names gn
      with Not_found ->
        let pos = t.pos in
        t.pos <- succ t.pos;
        Global_name.Hashtbl.add t.names gn pos;
        pos
    in
    List.iter compunit.cu_reloc ~f:(fun (reloc, pos) ->
        let patch name = gen_patch_int code pos name in
        match reloc with
        | ((Reloc_getglobal id) [@if ocaml_version < (5, 2, 0)]) ->
            let gn : Global_name.t =
              if Ident.is_predef id
              then Glob_predef (Predef (Ident.name id))
              else Glob_compunit (Compunit (Ident.name id))
            in
            patch (next gn)
        | ((Reloc_setglobal id) [@if ocaml_version < (5, 2, 0)]) ->
            patch (next (Glob_compunit (Compunit (Ident.name id))))
        | ((Reloc_getcompunit (Compunit id))
           [@if (not oxcaml) && ocaml_version >= (5, 2, 0)]) ->
            patch (next (Glob_compunit (Compunit id)))
        | ((Reloc_getcompunit id) [@if oxcaml]) ->
            patch
              (next
                 (Glob_compunit
                    (Compunit (Ocaml_compiler.Compilation_unit.full_path_as_string id))))
        | ((Reloc_getpredef (Predef_exn id)) [@if ocaml_version >= (5, 2, 0)]) ->
            patch (next (Glob_predef (Predef id)))
        | ((Reloc_setcompunit (Compunit id))
           [@if (not oxcaml) && ocaml_version >= (5, 2, 0)]) ->
            patch (next (Glob_compunit (Compunit id)))
        | ((Reloc_setcompunit id) [@if oxcaml]) ->
            patch
              (next
                 (Glob_compunit
                    (Compunit (Ocaml_compiler.Compilation_unit.full_path_as_string id))))
        | _ -> ())

  let primitives t =
    let l = String.Hashtbl.length t.primitives in
    let a = Array.make l "" in
    String.Hashtbl.iter (fun name i -> a.(i) <- name) t.primitives;
    a

  let constants t = Array.of_list (List.rev t.constants)

  let make_globals t =
    let primitives = primitives t in
    let constants = constants t in
    let globals = make_globals (Array.length constants) constants primitives in
    resize_globals globals t.pos;
    Global_name.Hashtbl.iter (fun gn i -> globals.named_value.(i) <- Some gn) t.names;
    globals
end

let from_compilation_units ~includes:_ ~include_cmis ~hints ~debug_data l =
  let reloc = Reloc.create () in
  List.iter l ~f:(fun (compunit, code) -> Reloc.step1 reloc compunit code);
  List.iter l ~f:(fun (compunit, code) -> Reloc.step2 reloc compunit code);
  let globals = Reloc.make_globals reloc in
  let code =
    let l = List.map l ~f:(fun (_, c) -> Bytes.to_string c) in
    String.concat ~sep:"" l
  in
  let prog = parse_bytecode code globals hints debug_data in
  let body =
    Array.fold_right_i globals.vars ~init:[] ~f:(fun i var l ->
        match var with
        | Some x when globals.is_const.(i) -> (
            match i < Array.length globals.constants, globals.named_value.(i) with
            | true, _ ->
                let l = register_global globals i l in
                let cst = globals.constants.(i) in
                (match cst, Code.Var.get_name x with
                | String str, None ->
                    Var.set_name x ~generated:true (Printf.sprintf "cst_%s" str)
                | _ -> ());
                Let (x, Constant cst) :: l
            | false, Some gn ->
                (* Cross-unit reference: initialize via
                   caml_get_global or caml_get_global_predef *)
                let name = Global_name.to_string gn in
                let prim =
                  if Global_name.is_predef gn
                  then "caml_get_global_predef"
                  else "caml_get_global"
                in
                Var.set_name x name;
                Let
                  ( x
                  , Prim
                      ( Extern (prim, None)
                      , [ Pc (NativeString (Native_string.of_string name)) ] ) )
                :: l
            | false, None -> l)
        | _ -> l)
  in
  let body =
    List.fold_left l ~init:body ~f:(fun body (compunit, _) ->
        emit_block_descs (Ocaml_compiler.Cmo_format.block_descs compunit) body)
  in
  let cmis =
    if include_cmis
    then
      List.fold_left l ~init:StringSet.empty ~f:(fun acc (compunit, _) ->
          let (Global_name.Compunit name) = Ocaml_compiler.Cmo_format.name compunit in
          StringSet.add name acc)
    else StringSet.empty
  in
  { code = prepend prog body; cmis; debug = Debug.summarize debug_data }

let from_cmo ?(includes = []) ?(include_cmis = false) ?(debug = false) compunit ic =
  let debug_data = Debug.create ~include_cmis debug in
  seek_in ic compunit.Cmo_format.cu_pos;
  let code = Bytes.create compunit.Cmo_format.cu_codesize in
  really_input ic code 0 compunit.Cmo_format.cu_codesize;
  let t = Timer.make () in
  if Debug.dbg_section_needed debug_data && compunit.Cmo_format.cu_debug <> 0
  then (
    seek_in ic compunit.Cmo_format.cu_debug;
    Debug.read_event_list debug_data ~crcs:[] ~includes ~orig:0 ic);
  if times () then Format.eprintf "    read debug events: %a@." Timer.print t;
  let hints = Hints.create () in
  if Ocaml_compiler.Cmo_format.hints_size compunit > 0
  then (
    seek_in ic (Ocaml_compiler.Cmo_format.hints_pos compunit);
    Hints.read hints ~orig:0 ic);
  let p =
    from_compilation_units ~includes ~include_cmis ~hints ~debug_data [ compunit, code ]
  in
  Code.invariant p.code;
  p

let from_cma ?(includes = []) ?(include_cmis = false) ?(debug = false) lib ic =
  let debug_data = Debug.create ~include_cmis debug in
  let hints = Hints.create () in
  let orig = ref 0 in
  let t = ref 0. in
  let units =
    List.map lib.Cmo_format.lib_units ~f:(fun compunit ->
        seek_in ic compunit.Cmo_format.cu_pos;
        let code = Bytes.create compunit.Cmo_format.cu_codesize in
        really_input ic code 0 compunit.Cmo_format.cu_codesize;
        let t0 = Timer.make () in
        if Debug.dbg_section_needed debug_data && compunit.Cmo_format.cu_debug <> 0
        then (
          seek_in ic compunit.Cmo_format.cu_debug;
          Debug.read_event_list debug_data ~crcs:[] ~includes ~orig:!orig ic);
        if Ocaml_compiler.Cmo_format.hints_size compunit > 0
        then (
          seek_in ic (Ocaml_compiler.Cmo_format.hints_pos compunit);
          Hints.read hints ~orig:!orig ic);
        t := !t +. Timer.get t0;
        orig := !orig + compunit.Cmo_format.cu_codesize;
        compunit, code)
  in
  if times () then Format.eprintf "    read debug events: %.2f@." !t;
  let p = from_compilation_units ~includes ~include_cmis ~hints ~debug_data units in
  Code.invariant p.code;
  p

let from_channel ic =
  let format =
    try
      let header = really_input_string ic Magic_number.size in
      `Pre (Magic_number.of_string header)
    with _ ->
      let pos_magic = in_channel_length ic - Magic_number.size in
      seek_in ic pos_magic;
      let header = really_input_string ic Magic_number.size in
      `Post (Magic_number.of_string header)
  in
  match format with
  | `Pre magic -> (
      match Magic_number.kind magic with
      | `Cmo ->
          if
            Config.Flag.check_magic ()
            && not (Magic_number.equal magic Magic_number.current_cmo)
          then raise Magic_number.(Bad_magic_version magic);
          let compunit_pos = input_binary_int ic in
          seek_in ic compunit_pos;
          let compunit : Ocaml_compiler.Cmo_format.t = input_value ic in
          `Cmo compunit
      | `Cma ->
          if
            Config.Flag.check_magic ()
            && not (Magic_number.equal magic Magic_number.current_cma)
          then raise Magic_number.(Bad_magic_version magic);
          let pos_toc = input_binary_int ic in
          (* Go to table of contents *)
          seek_in ic pos_toc;
          let lib : Cmo_format.library = input_value ic in
          `Cma lib
      | _ -> raise Magic_number.(Bad_magic_number (to_string magic)))
  | `Post magic -> (
      match Magic_number.kind magic with
      | `Exe ->
          if
            Config.Flag.check_magic ()
            && not (Magic_number.equal magic Magic_number.current_exe)
          then raise Magic_number.(Bad_magic_version magic);
          `Exe
      | _ -> raise Magic_number.(Bad_magic_number (to_string magic)))

let predefined_exceptions () =
  (* Register predefined exceptions in case of separate compilation *)
  let body =
    let open Code in
    List.map predefined_exceptions ~f:(fun (index, name) ->
        assert (String.is_valid_utf_8 name);
        let exn = Var.fresh () in
        let v_name = Var.fresh () in
        let v_index = Var.fresh () in
        let by_index =
          match Config.target () with
          | `Wasm -> Some index
          | `JavaScript -> None
        in
        [ Let (v_name, Constant (String name))
        ; Let
            ( v_index
            , Constant
                (Int
                   ((* Predefined exceptions are registered in
                       Symtable.init with [-index - 1] *)
                    Targetint.of_int_exn
                      (-index - 1))) )
        ; Let
            (exn, Block (248, [| v_name; v_index |], NotArray, Immutable, Block_desc.none))
        ]
        @ register_global_instrs exn ~name:(Glob_predef (Predef name)) ?by_index [])
    |> List.concat
  in
  let block = { params = []; body; branch = Stop } in
  let unit_info =
    { Unit_info.provides = Global_name.Compunit_set.empty
    ; requires = Global_name.Compunit_set.empty
    ; force_link = true
    ; effects_without_cps = false
    ; primitives = []
    ; aliases = []
    }
  in
  { start = 0; blocks = Addr.Map.singleton 0 block; free_pc = 1 }, unit_info

let link_info ~symbols ~primitives ~crcs ~num_globals =
  let primitives = StringSet.elements primitives in
  let body = emit_link_info ~symbols ~primitives ~crcs ~num_globals [] in
  let block = { params = []; body; branch = Stop } in
  { start = 0; blocks = Addr.Map.singleton 0 block; free_pc = 1 }
