(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2010 Jérôme Vouillon
 * Laboratoire PPS - CNRS Université Paris Diderot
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
open! Stdlib
open Code
open Flow

let times = Debug.find "times"

let stats = Debug.find "stats"

let debug_stats = Debug.find "stats-debug"

let specialize_instr opt_count ~target ~named_value_lookups_known info i =
  match i, target with
  | Let (x, Prim (Extern ("caml_format_int", _), [ y; z ])), `JavaScript -> (
      (* We can implement the special case where the format string is "%s" in JavaScript
         in a concise and efficient way with [""+x]. It does not make as much sense in
         Wasm to have a special case for this. *)
      match the_string_of info y with
      | Some "%d" -> (
          incr opt_count;
          match the_int info z with
          | Some i -> Let (x, Constant (String (Targetint.to_string i)))
          | None -> Let (x, Prim (Extern ("%caml_format_int_special", None), [ z ])))
      | _ -> i)
  | Let (x, Prim (Extern ("%caml_format_int_special", _), [ z ])), `JavaScript -> (
      match the_int info z with
      | Some i ->
          incr opt_count;
          Let (x, Constant (String (Targetint.to_string i)))
      | None -> i)
  | ( Let (x, Prim (Extern (("caml_make_vect" | "caml_array_make"), _), [ y; z ]))
    , `JavaScript ) -> (
      (* Allocate float arrays with double elements from the start: with V8,
         storing a float into an array of small integers requires converting
         (and copying) the whole array. *)
      let eq e1 e2 = Option.value ~default:false (Constant.ocaml_equal e1 e2) in
      match the_const_of ~eq info z with
      | Some (Float _) ->
          incr opt_count;
          Let (x, Prim (Extern ("caml_array_make_float", None), [ y; z ]))
      | _ -> i)
  (* inline the String constant argument so that generate.ml can attempt to parse it *)
  | ( Let
        ( x
        , Prim
            ( Extern ((("caml_js_var" | "caml_js_expr" | "caml_pure_js_expr") as prim), _)
            , [ (Pv _ as y) ] ) )
    , _ ) -> (
      match the_string_of info y with
      | Some s ->
          incr opt_count;
          Let (x, Prim (Extern (prim, None), [ Pc (String s) ]))
      | _ -> i)
  | ( Let (x, Prim (Extern (("caml_register_named_value" as prim), _), [ (Pv _ as y); z ]))
    , _ ) -> (
      match the_string_of info y with
      | Some s when Primitive.need_named_value s || not named_value_lookups_known ->
          incr opt_count;
          Let (x, Prim (Extern (prim, None), [ Pc (String s); z ]))
      | Some _ ->
          (* The name is never looked up: the registration can be
             removed. *)
          incr opt_count;
          Let (x, Constant (Int Targetint.zero))
      | None -> i)
  | Let (x, Prim (Extern ("caml_js_call", _), [ f; o; a ])), _ -> (
      match the_block_contents_of info a with
      | Some a ->
          incr opt_count;
          let a = Array.map a ~f:(fun x -> Pv x) in
          Let (x, Prim (Extern ("%caml_js_opt_call", None), f :: o :: Array.to_list a))
      | _ -> i)
  | Let (x, Prim (Extern ("caml_js_fun_call", _), [ f; a ])), _ -> (
      match the_block_contents_of info a with
      | Some a ->
          incr opt_count;
          let a = Array.map a ~f:(fun x -> Pv x) in
          Let (x, Prim (Extern ("%caml_js_opt_fun_call", None), f :: Array.to_list a))
      | _ -> i)
  | Let (x, Prim (Extern ("caml_js_meth_call", _), [ o; m; a ])), _ -> (
      match the_string_of info m with
      | Some m when Javascript.is_ident m -> (
          match the_block_contents_of info a with
          | Some a ->
              incr opt_count;
              let a = Array.map a ~f:(fun x -> Pv x) in
              Let
                ( x
                , Prim
                    ( Extern ("%caml_js_opt_meth_call", None)
                    , o
                      :: Pc (NativeString (Native_string.of_string m))
                      :: Array.to_list a ) )
          | None -> i)
      | _ -> i)
  | Let (x, Prim (Extern ("caml_js_new", _), [ c; a ])), _ -> (
      match the_block_contents_of info a with
      | Some a ->
          incr opt_count;
          let a = Array.map a ~f:(fun x -> Pv x) in
          Let (x, Prim (Extern ("%caml_js_opt_new", None), c :: Array.to_list a))
      | _ -> i)
  | Let (x, Prim (Extern ("caml_js_object", _), [ a ])), _ -> (
      try
        let a =
          match the_def_of info a with
          | Some (Block (_, a, _, _, _)) -> a
          | _ -> raise Exit
        in
        let a =
          Array.map a ~f:(fun x ->
              match the_def_of info (Pv x) with
              | Some (Block (_, [| k; v |], _, _, _)) ->
                  let k =
                    match the_string_of info (Pv k) with
                    | Some s when String.is_valid_utf_8 s ->
                        Pc (NativeString (Native_string.of_string s))
                    | Some _ | None -> raise Exit
                  in
                  [ k; Pv v ]
              | Some (Constant (Tuple (0, [| String k; v |], (NotArray | Unknown), _)))
                when String.is_valid_utf_8 k ->
                  [ Pc (NativeString (Native_string.of_string k)); Pc v ]
              | Some _ | None -> raise Exit)
        in
        incr opt_count;
        Let
          (x, Prim (Extern ("%caml_js_opt_object", None), List.flatten (Array.to_list a)))
      with Exit -> i)
  | Let (x, Prim (Extern ("caml_js_get", _), [ o; (Pv _ as f) ])), _ -> (
      match the_native_string_of info f with
      | Some s ->
          incr opt_count;
          Let (x, Prim (Extern ("caml_js_get", None), [ o; Pc (NativeString s) ]))
      | _ -> i)
  | Let (x, Prim (Extern ("caml_js_set", _), [ o; (Pv _ as f); v ])), _ -> (
      match the_native_string_of info f with
      | Some s ->
          incr opt_count;
          Let (x, Prim (Extern ("caml_js_set", None), [ o; Pc (NativeString s); v ]))
      | _ -> i)
  | Let (x, Prim (Extern ("caml_js_delete", _), [ o; (Pv _ as f) ])), _ -> (
      match the_native_string_of info f with
      | Some s ->
          incr opt_count;
          Let (x, Prim (Extern ("caml_js_delete", None), [ o; Pc (NativeString s) ]))
      | _ -> i)
  | ( Let
        (x, Prim (Extern (("caml_jsstring_of_string" | "caml_js_from_string"), _), [ y ]))
    , _ ) -> (
      match the_string_of info y with
      | Some s when String.is_valid_utf_8 s ->
          incr opt_count;
          Let (x, Constant (NativeString (Native_string.of_string s)))
      | Some _ | None -> i)
  | Let (x, Prim (Extern ("caml_jsbytes_of_string", _), [ y ])), _ -> (
      match the_string_of info y with
      | Some s ->
          incr opt_count;
          Let (x, Constant (NativeString (Native_string.of_bytestring s)))
      | None -> i)
  | Let (x, Prim (Extern ("%int_mul", _), [ y; z ])), `JavaScript -> (
      let limit = Targetint.of_int_exn 0x200000 in
      (* Using * to multiply integers in JavaScript yields a float; and if the
           float is large enough, some bits can be lost. So, in the general case,
           we have to use Math.imul. There is no such issue in Wasm. *)
      match the_int info y, the_int info z with
      | Some j, _ when Targetint.(abs j < limit) ->
          incr opt_count;
          Let (x, Prim (Extern ("%direct_int_mul", None), [ y; z ]))
      | _, Some j when Targetint.(abs j < limit) ->
          incr opt_count;
          Let (x, Prim (Extern ("%direct_int_mul", None), [ y; z ]))
      | _ -> i)
  | Let (x, Prim (Extern ("%int_div", _), [ y; z ])), _ -> (
      match the_int info z with
      | Some j when not (Targetint.is_zero j) ->
          incr opt_count;
          Let (x, Prim (Extern ("%direct_int_div", None), [ y; z ]))
      | _ -> i)
  | Let (x, Prim (Extern ("%int_mod", _), [ y; z ])), _ -> (
      match the_int info z with
      | Some j when not (Targetint.is_zero j) ->
          incr opt_count;
          Let (x, Prim (Extern ("%direct_int_mod", None), [ y; z ]))
      | _ -> i)
  | Let (x, Prim (Extern ("caml_jsoo_runtime_value", _), [ nm ])), _ -> (
      match the_string_of info nm with
      | Some nm when Javascript.is_ident nm ->
          incr opt_count;
          Let (x, Prim (Extern ("caml_jsoo_runtime_value", None), [ Pc (String nm) ]))
      | _ -> i)
  | _, _ -> i

let skip_event cont (Event _ :: l | l) = cont l

let recognize_string_length cont =
  skip_event
  @@ fun l ->
  match l with
  | (Let (len, Prim (Extern ("caml_ml_string_length", _), [ Pv str ])) as i) :: l ->
      cont i ~len ~str l
  | _ -> None

let recognize_int_add ~x ~y cont =
  skip_event
  @@ fun l ->
  match l with
  | (Let (res, Prim (Extern ("%int_add", _), [ Pv x'; Pv y' ])) as i) :: l
    when Code.Var.equal x x' && Code.Var.equal y y' -> cont i ~res l
  | _ -> None

let recognize_create_bytes ~len cont =
  skip_event
  @@ fun l ->
  match l with
  | Let (bytes, Prim (Extern ("caml_create_bytes", _), [ Pv len' ])) :: l
    when Code.Var.equal len len' -> cont ~bytes l
  | _ -> None

let recognize_blit_string ~str ~bytes ~ofs ~len cont =
  skip_event
  @@ fun l ->
  match l with
  | Let
      ( _
      , Prim
          ( Extern ("caml_blit_string", _)
          , [ Pv str'; Pc (Int zero); Pv bytes'; ofs'; Pv len' ] ) )
    :: l
    when Code.Var.equal str str'
         && Targetint.is_zero zero
         && Code.Var.equal bytes bytes'
         && Code.Var.equal len len'
         &&
         match ofs, ofs' with
         | Pc (Int ofs), Pc (Int ofs') -> Targetint.equal ofs ofs'
         | Pv ofs, Pv ofs' -> Code.Var.equal ofs ofs'
         | _ -> false -> cont l
  | _ -> None

let recognize_string_of_bytes ~bytes cont =
  skip_event
  @@ fun l ->
  match l with
  | Let (str, Prim (Extern ("caml_string_of_bytes", _), [ Pv bytes' ])) :: l
    when Code.Var.equal bytes bytes' -> cont ~str l
  | _ -> None

let recognize_empty_body cont =
  skip_event @@ fun l -> if List.is_empty l then cont () else None

let specialize_string_concat opt_count l =
  Option.value
    ~default:l
    (l
    |> recognize_string_length
       @@ fun len1 ~len:alen ~str:a ->
       recognize_string_length
       @@ fun len2 ~len:blen ~str:b ->
       recognize_int_add ~x:alen ~y:blen
       @@ fun len3 ~res:len ->
       recognize_create_bytes ~len
       @@ fun ~bytes ->
       recognize_blit_string ~str:a ~bytes ~ofs:(Pc (Int Targetint.zero)) ~len:alen
       @@ recognize_blit_string ~str:b ~bytes ~ofs:(Pv alen) ~len:blen
       @@ recognize_string_of_bytes ~bytes
       @@ fun ~str ->
       recognize_empty_body
       @@ fun () ->
       incr opt_count;
       Some
         [ len1
         ; len2
         ; len3
         ; Let (str, Prim (Extern ("caml_string_concat", None), [ Pv a; Pv b ]))
         ; Let (bytes, Prim (Extern ("caml_bytes_of_string", None), [ Pv str ]))
         ])

let idx_equal (v1, c1) (v2, c2) =
  Code.Var.equal v1 v2
  &&
  match c1, c2 with
  | `Cst a, `Cst b -> Targetint.equal a b
  | `Var a, `Var b -> Code.Var.equal a b
  | `Cst _, `Var _ | `Var _, `Cst _ -> false

let indexing_primitives l =
  let h = String.Hashtbl.create 16 in
  List.iter l ~f:(fun prim ->
      List.iter [ "int32"; "nativeint"; "int64" ] ~f:(fun int ->
          String.Hashtbl.add
            h
            (prim ^ "_indexed_by_" ^ int)
            ("caml_checked_" ^ int ^ "_to_int", prim)));
  h

let getters =
  indexing_primitives
    [ "caml_array_get"
    ; "caml_string_geti8"
    ; "caml_string_geti16"
    ; "caml_string_get16"
    ; "caml_string_get32"
    ; "caml_string_get64"
    ; "caml_string_getf32"
    ; "caml_bytes_geti8"
    ; "caml_bytes_geti16"
    ; "caml_bytes_get16"
    ; "caml_bytes_get32"
    ; "caml_bytes_get64"
    ; "caml_bytes_getf32"
    ; "caml_ba_uint8_geti8"
    ; "caml_ba_uint8_geti16"
    ; "caml_ba_uint8_get16"
    ; "caml_ba_uint8_get32"
    ; "caml_ba_uint8_get64"
    ; "caml_ba_uint8_getf32"
    ]

let setters =
  indexing_primitives
    [ "caml_array_set"
    ; "caml_bytes_set8"
    ; "caml_bytes_set16"
    ; "caml_bytes_set32"
    ; "caml_bytes_set64"
    ; "caml_bytes_setf32"
    ; "caml_ba_uint8_set8"
    ; "caml_ba_uint8_set16"
    ; "caml_ba_uint8_set32"
    ; "caml_ba_uint8_set64"
    ; "caml_ba_uint8_setf32"
    ]

let make_vect x y constant acc =
  let c = Var.fresh () in
  Let (x, Prim (Extern ("caml_make_vect", None), [ y; Pv c ]))
  :: Let (c, Constant constant)
  :: acc

let specialize_instrs ~target ~named_value_lookups_known opt_count info l =
  let rec aux info checks l acc =
    match l with
    | [] -> List.rev acc
    | i :: r -> (
        (* We make bound checking explicit. Then, we can remove duplicated
           bound checks. Also, it appears to be more efficient to inline
           the array access. The bound checking function returns the array,
           which allows to produce more compact code. *)
        match i with
        | Let (x, Prim (Extern (prim, _), [ y; z ])) when String.Hashtbl.mem getters prim
          ->
            incr opt_count;
            let conv, access = String.Hashtbl.find getters prim in
            let z' = Code.Var.fresh () in
            let r =
              Let (z', Prim (Extern (conv, None), [ z ]))
              (* The recursive call to [aux] will optimize
                 [caml_array_get] into a nominally "unsafe" (but
                 guarded) access. *)
              :: Let (x, Prim (Extern (access, None), [ y; Pv z' ]))
              :: r
            in
            aux info checks r acc
        | Let
            ( x
            , Prim
                ( Extern
                    ( (( "caml_array_get"
                       | "caml_array_get_float"
                       | "caml_floatarray_get"
                       | "caml_array_get_addr" ) as prim)
                    , hint )
                , [ Pv y; z ] ) ) ->
            let idx =
              match the_int info z with
              | Some idx -> `Cst idx
              | None -> (
                  match z with
                  | Pv z -> `Var z
                  | Pc _ -> assert false)
            in
            let instr y =
              let prim =
                match prim with
                | "caml_array_get" -> Extern ("caml_array_unsafe_get", None)
                | "caml_array_get_float" | "caml_floatarray_get" ->
                    Extern ("caml_floatarray_unsafe_get", None)
                | "caml_array_get_addr" -> (
                    match hint with
                    | Some Hint_immediate_result -> Array_get Immediate
                    | Some (Hint_unsafe | Hint_int _ | Hint_bigarray _ | Hint_primitive _)
                    | None -> Array_get Non_float)
                | _ -> assert false
              in
              Let (x, Prim (prim, [ Pv y; z ]))
            in
            if List.mem ~eq:idx_equal (y, idx) checks
            then (
              incr opt_count;
              let acc = instr y :: acc in
              aux info checks r acc)
            else
              let check =
                match prim with
                | "caml_array_get" -> "caml_check_bound_gen"
                | "caml_array_get_float" | "caml_floatarray_get" ->
                    "caml_check_bound_float"
                | "caml_array_get_addr" -> "caml_check_bound"
                | _ -> assert false
              in
              let y' = Code.Var.fresh () in
              incr opt_count;
              let acc =
                instr y' :: Let (y', Prim (Extern (check, None), [ Pv y; z ])) :: acc
              in
              aux info ((y, idx) :: checks) r acc
        | Let (x, Prim (Extern (prim, _), [ y; z; w ]))
          when String.Hashtbl.mem setters prim ->
            incr opt_count;
            let conv, setter = String.Hashtbl.find setters prim in
            let z' = Code.Var.fresh () in
            let r =
              Let (z', Prim (Extern (conv, None), [ z ]))
              (* The recursive call to [aux] will optimize
                 [caml_array_set] into a nominally "unsafe" (but
                 guarded) access. *)
              :: Let (x, Prim (Extern (setter, None), [ y; Pv z'; w ]))
              :: r
            in
            aux info checks r acc
        | Let
            ( x
            , Prim
                ( Extern
                    ( (( "caml_array_set"
                       | "caml_array_set_float"
                       | "caml_floatarray_set"
                       | "caml_array_set_addr" ) as prim)
                    , _ )
                , [ Pv y; z; t ] ) ) ->
            let idx =
              match the_int info z with
              | Some idx -> `Cst idx
              | None -> (
                  match z with
                  | Pv z -> `Var z
                  | Pc _ -> assert false)
            in
            let instr y =
              let prim =
                match prim with
                | "caml_array_set" -> "caml_array_unsafe_set"
                | "caml_array_set_float" | "caml_floatarray_set" ->
                    "caml_floatarray_unsafe_set"
                | "caml_array_set_addr" -> "caml_array_unsafe_set_addr"
                | _ -> assert false
              in
              Let (x, Prim (Extern (prim, None), [ Pv y; z; t ]))
            in
            if List.mem ~eq:idx_equal (y, idx) checks
            then (
              incr opt_count;
              let acc = instr y :: acc in
              aux info checks r acc)
            else
              let check =
                match prim with
                | "caml_array_set" -> "caml_check_bound_gen"
                | "caml_array_set_float" | "caml_floatarray_set" ->
                    "caml_check_bound_float"
                | "caml_array_set_addr" -> "caml_check_bound"
                | _ -> assert false
              in
              let y' = Code.Var.fresh () in
              let acc =
                instr y' :: Let (y', Prim (Extern (check, None), [ Pv y; z ])) :: acc
              in
              incr opt_count;
              aux info ((y, idx) :: checks) r acc
        | Let (x, Prim (Extern ("caml_make_unboxed_int32_vect_bytecode", _), [ y ])) ->
            incr opt_count;
            aux info checks r (make_vect x y (Int32 0l) acc)
        | Let (x, Prim (Extern ("caml_make_unboxed_int64_vect_bytecode", _), [ y ])) ->
            incr opt_count;
            aux info checks r (make_vect x y (Int64 0L) acc)
        | Let (x, Prim (Extern ("caml_make_unboxed_nativeint_vect_bytecode", _), [ y ]))
          ->
            incr opt_count;
            aux info checks r (make_vect x y (NativeInt 0l) acc)
        | Let (x, Prim (Extern ("caml_make_unboxed_float32_vect_bytecode", _), [ y ])) ->
            incr opt_count;
            aux info checks r (make_vect x y (Float32 0L) acc)
        | _ ->
            let i =
              specialize_instr ~target ~named_value_lookups_known opt_count info i
            in
            aux info checks r (i :: acc))
  in
  aux info [] l []

let specialize_all_instrs ~target ~named_value_lookups_known opt_count info p =
  let blocks =
    Addr.Map.map
      (fun block ->
        let body =
          specialize_instrs
            ~target
            ~named_value_lookups_known
            opt_count
            info
            (specialize_string_concat opt_count block.body)
        in
        (* Keep the block as is when it is unchanged, to preserve sharing *)
        if List.equal ~eq:phys_equal body block.body
        then block
        else { block with Code.body })
      p.blocks
  in
  { p with blocks }

(****)

let f ~named_value_lookups_known info p =
  Code.invariant p;
  let previous_p = p in
  let t = Timer.make () in
  let opt_count = ref 0 in
  let p =
    specialize_all_instrs
      ~target:(Config.target ())
      ~named_value_lookups_known
      opt_count
      info
      p
  in
  if times () then Format.eprintf "  specialize_js: %a@." Timer.print t;
  if stats () then Format.eprintf "Stats - specialize_js: %d@." !opt_count;
  if debug_stats ()
  then Code.check_updates ~name:"specialize_js" previous_p p ~updates:!opt_count;
  Code.invariant p;
  p

let f_once_before p =
  let rec loop acc l =
    match l with
    | [] -> List.rev acc
    | i :: r -> (
        match i with
        | Let
            ( x
            , (Prim
                 ( Extern
                     ( ( "caml_array_set"
                       | "caml_array_unsafe_set"
                       | "caml_array_set_float"
                       | "caml_floatarray_set"
                       | "caml_array_set_addr"
                       | "caml_array_unsafe_set_float"
                       | "caml_floatarray_unsafe_set" )
                     , _ )
                 , [ _; _; _ ] ) as p) ) ->
            let x' = Code.Var.fork x in
            let acc = Let (x', p) :: Let (x, Constant (Int Targetint.zero)) :: acc in
            loop acc r
        | _ -> loop (i :: acc) r)
  in
  let blocks =
    Addr.Map.map
      (fun block ->
        let body = loop [] block.body in
        (* Keep the block as is when it is unchanged, to preserve sharing *)
        if List.equal ~eq:phys_equal body block.body
        then block
        else { block with Code.body })
      p.blocks
  in
  let p = { p with blocks } in
  Code.invariant p;
  p

let rec args_equal xs ys =
  match xs, ys with
  | [], [] -> true
  | x :: xs, Pv y :: ys -> Code.Var.compare x y = 0 && args_equal xs ys
  | _ -> false

let f_once_after p =
  let first_class_primitives =
    match Config.target (), Config.effects () with
    | `JavaScript, `Disabled -> true
    | `JavaScript, (`Cps | `Double_translation) | `Wasm, _ -> false
    | `JavaScript, (`Jspi | `Native) -> assert false
  in
  let f = function
    | Let (x, Closure (l, (pc, []), _)) as i -> (
        let block = Addr.Map.find pc p.blocks in
        match block with
        | { body =
              ( [ Let (y, Prim (Extern (prim, _), args)) ]
              | [ Event _; Let (y, Prim (Extern (prim, _), args)) ]
              | [ Event _; Let (y, Prim (Extern (prim, _), args)); Event _ ] )
          ; branch = Return y'
          ; params = []
          } ->
            let len = List.length l in
            if
              Code.Var.compare y y' = 0
              && Primitive.has_arity prim len
              && args_equal l args
            then Let (x, Special (Alias_prim prim))
            else i
        | _ -> i)
    | i -> i
  in
  if first_class_primitives
  then (
    let blocks =
      Addr.Map.map
        (fun block ->
          let body = List.map_sharing block.body ~f in
          if phys_equal body block.body then block else { block with Code.body })
        p.blocks
    in
    let p = Deadcode.remove_unused_blocks { p with blocks } in
    Code.invariant p;
    p)
  else p
