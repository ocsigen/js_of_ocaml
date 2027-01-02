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
open Code

let stats = Debug.find "stats"

let times = Debug.find "times"

type t =
  { raising_funcs : Var.Set.t
  ; raising_calls : Var.Set.t
  ; cold_raises : Var.Set.t
  }

let empty =
  { raising_funcs = Var.Set.empty
  ; raising_calls = Var.Set.empty
  ; cold_raises = Var.Set.empty
  }

let enabled () =
  match Config.target (), Config.effects () with
  | `JavaScript, (`Disabled | `Cps | `Double_translation) ->
      Config.Flag.exn_sentinel () && Config.Flag.optcall ()
  | `JavaScript, (`Jspi | `Native)
  | `Wasm, (`Disabled | `Cps | `Double_translation | `Jspi | `Native) -> false

(* Predefined exceptions which are seldom caught: raising them does
   not make a function raising, they are thrown. *)
let cold_names =
  [ "Match_failure"; "Assert_failure"; "Undefined_recursive_module"; "Invalid_argument" ]

let cold_exceptions ?info p =
  let def =
    match info with
    | Some info ->
        fun x ->
          if Var.idx x < Array.length info.Global_flow.info_defs
          then
            match info.Global_flow.info_defs.(Var.idx x) with
            | Expr e -> Some e
            | Phi _ -> None
          else None
    | None ->
        let defs = Var.Hashtbl.create 1024 in
        Addr.Map.iter
          (fun _ block ->
            List.iter block.body ~f:(fun i ->
                match i with
                | Let (x, e) -> Var.Hashtbl.replace defs x e
                | _ -> ()))
          p.blocks;
        Var.Hashtbl.find_opt defs
  in
  (* Predefined exceptions are registered in Symtable.init with
     [-index - 1] *)
  let cold_ids =
    Runtimedef.builtin_exceptions
    |> Array.to_list
    |> List.mapi ~f:(fun i name -> i, name)
    |> List.filter_map ~f:(fun (i, name) ->
        if List.mem ~eq:String.equal name cold_names
        then Some (Targetint.of_int_exn (-i - 1))
        else None)
  in
  let cold_id n = List.mem ~eq:Targetint.equal n cold_ids in
  (* Separate compilation: predefined exceptions are retrieved by name *)
  let predef e =
    match e with
    | Some (Prim (Extern ("caml_get_global_predef", _), [ Pc (NativeString name) ])) ->
        Some name
    | _ -> None
  in
  (* The values [x] may be bound to *)
  let values x =
    let e = def x in
    match e, info with
    | Some (Block _ | Constant _), _ -> Some (Var.Set.singleton x)
    | _ when Option.is_some (predef e) -> Some (Var.Set.singleton x)
    | _, None -> None
    | _, Some info -> (
        if Var.idx x >= Var.Tbl.length info.Global_flow.info_approximation
        then None
        else
          match Var.Tbl.get info.Global_flow.info_approximation x with
          | Values { known; others = false } -> Some known
          | Values { others = true; _ } | Top -> None)
  in
  let cold_tag t =
    let e = def t in
    match e with
    | Some (Constant (Tuple (248, [| _; Int n |], _, _))) -> cold_id n
    | Some (Block (248, [| _; id |], _, _, _)) -> (
        match def id with
        | Some (Constant (Int n)) -> cold_id n
        | _ -> false)
    | _ -> (
        match predef e with
        | Some name ->
            List.exists cold_names ~f:(fun name' ->
                Native_string.equal name (Native_string.of_string name'))
        | None -> false)
  in
  fun x ->
    match values x with
    | None -> false
    | Some s ->
        Var.Set.for_all
          (fun v ->
            match def v with
            | Some (Block (0, a, _, _, _)) when Array.length a > 0 -> (
                match values a.(0) with
                | None -> false
                | Some s -> Var.Set.for_all cold_tag s)
            | _ -> false)
          s

(* The exceptions raised by a [Raise] which are seldom caught, and are
   thus thrown *)
let cold_raises ~cold p =
  Addr.Map.fold
    (fun _ block s ->
      match block.branch with
      | Raise (x, _) when cold x -> Var.Set.add x s
      | _ -> s)
    p.blocks
    Var.Set.empty

(* With effects, the result of a CPS call or of a trampolined call is
   not tested: such calls are not rewritten, so that they call the
   wrapper of a wrapped function, and the functions only called
   directly that they call cannot be raising. A CPS call to a function
   with a CPS version (double translation) is fine, as it calls the
   CPS version. CPS functions cannot be raising: their result is the
   one of their continuation. *)
let cps_site ~in_cps ~trampolined_calls x =
  Var.Set.mem x in_cps || Var.Set.mem x trampolined_calls

(* The functions called at a CPS or trampolined call site whose result
   is not tested *)
let unchecked_callees ~in_cps ~trampolined_calls p info =
  let unchecked_callees = Var.Hashtbl.create 16 in
  if not (Var.Set.is_empty in_cps && Var.Set.is_empty trampolined_calls)
  then
    Addr.Map.iter
      (fun _ block ->
        List.iter block.body ~f:(fun i ->
            match i with
            | Let (x, Apply { f; _ }) when cps_site ~in_cps ~trampolined_calls x -> (
                if Var.idx f < Var.Tbl.length info.Global_flow.info_approximation
                then
                  match Var.Tbl.get info.Global_flow.info_approximation f with
                  | Top -> ()
                  | Values { known; _ } ->
                      Var.Set.iter
                        (fun g ->
                          if
                            not
                              (Var.Set.mem x in_cps
                              && Var.Hashtbl.mem info.Global_flow.info_cps_versions g)
                          then Var.Hashtbl.replace unchecked_callees g ())
                        known)
            | _ -> ()))
      p.blocks;
  unchecked_callees

type known_call =
  { caller : Var.t option  (** The function performing the call *)
  ; pc : Addr.t  (** The block containing the call *)
  ; x : Var.t  (** The variable bound to the result *)
  ; f : Var.t  (** The variable called *)
  ; g : Var.t  (** The function called *)
  ; in_handler : bool
  }

(* The raising functions, and the known calls whose result can be
   tested *)
let raising_functions ~in_cps ~trampolined_calls ~cold p info call_info =
  let unchecked_callees = unchecked_callees ~in_cps ~trampolined_calls p info in
  let known_calls = ref [] in
  let raising =
    Call_graph_analysis.raising_functions
      ~cold
      ~on_call:(fun caller pc x ~f g ~in_handler ->
        if not (cps_site ~in_cps ~trampolined_calls x)
        then known_calls := { caller; pc; x; f; g; in_handler } :: !known_calls)
      p
      info
      call_info
      ~tail_calls:false
      (fun f ->
        not
          (Var.Set.mem f in_cps
          || Var.Hashtbl.mem unchecked_callees f
             && Call_graph_analysis.direct_calls_only call_info f))
  in
  raising, !known_calls

(* Where a call to a raising function is performed: under a handler;
   in a raising function, in tail position or not; outside of a
   raising function, where the exception is thrown *)
type context =
  [ `Handler
  | `Tail
  | `Return
  | `Throw
  ]

let call_context p raising { caller; pc; x; in_handler; _ } =
  if in_handler
  then `Handler
  else
    match caller with
    | Some h when Var.Hashtbl.mem raising h -> (
        let block = Addr.Map.find pc p.blocks in
        match block.branch, last_instr block.body with
        | Return y, Some (Let (x', _)) when Var.equal x y && Var.equal x x' -> `Tail
        | _ -> `Return)
    | Some _ | None -> `Throw

type plan =
  { bodies : Var.t Var.Hashtbl.t
        (** The bodies of the raising functions which can be called
            through closures *)
  ; throw_wrappers : Var.t Var.Hashtbl.t
        (** The throwing wrappers of raising functions only called
            directly *)
  ; body_props : unit Var.Hashtbl.t
        (** Wrapped functions whose body is retrieved through the wrapper
            at some call site *)
  ; calls : (Var.t * context) Var.Hashtbl.t
        (** The calls to raising functions, with the function called and
            where the call is performed *)
  ; call_blocks : unit Addr.Hashtbl.t  (** The blocks containing these calls *)
  }

let plan p call_info raising known_calls =
  let bodies = Var.Hashtbl.create 16 in
  Var.Hashtbl.iter
    (fun f () ->
      if not (Call_graph_analysis.direct_calls_only call_info f)
      then Var.Hashtbl.replace bodies f (Var.fork f))
    raising;
  let calls = Var.Hashtbl.create 128 in
  let call_blocks = Addr.Hashtbl.create 128 in
  (* Raising functions only called directly get a wrapper as well
     when it is called directly at enough call sites outside handlers,
     in non-raising functions: this is shorter than testing the result
     at each call site. *)
  let throw_counts = Var.Hashtbl.create 16 in
  let body_props = Var.Hashtbl.create 16 in
  List.iter known_calls ~f:(fun ({ pc; x; f; g; _ } as call) ->
      if Var.Hashtbl.mem raising g
      then (
        let context = call_context p raising call in
        Var.Hashtbl.replace calls x (g, context);
        Addr.Hashtbl.replace call_blocks pc ();
        if Poly.equal context `Throw
        then (
          if Var.equal f g && not (Var.Hashtbl.mem bodies g)
          then
            Var.Hashtbl.replace
              throw_counts
              g
              (1 + Option.value ~default:0 (Var.Hashtbl.find_opt throw_counts g)))
        else if (not (Var.equal f g)) && Var.Hashtbl.mem bodies g
        then Var.Hashtbl.replace body_props g ()));
  let throw_wrappers = Var.Hashtbl.create 16 in
  Var.Hashtbl.iter
    (fun f n -> if n >= 3 then Var.Hashtbl.replace throw_wrappers f (Var.fork f))
    throw_counts;
  { bodies; throw_wrappers; body_props; calls; call_blocks }

type state =
  { mutable raising_calls : Var.Set.t
  ; mutable free_pc : Addr.t
  ; mutable new_blocks : (Addr.t * block) list
  }

let rewrite_call plan st x f args exact yielding =
  match Var.Hashtbl.find_opt plan.calls x with
  | Some (g, context) -> (
      match context, Var.Hashtbl.find_opt plan.bodies g with
      | `Throw, Some _ ->
          (* The wrapper throws the exception *)
          [ Let (x, Apply { f; args; exact; yielding }) ]
      | `Throw, None when Var.Hashtbl.mem plan.throw_wrappers f ->
          [ Let
              ( x
              , Apply
                  { f = Var.Hashtbl.find plan.throw_wrappers f; args; exact; yielding } )
          ]
      | (`Throw | `Return | `Handler | `Tail), None ->
          (* A sentinel value returned by a tail call is returned as is *)
          if not (Poly.equal context `Tail)
          then st.raising_calls <- Var.Set.add x st.raising_calls;
          [ Let (x, Apply { f; args; exact; yielding }) ]
      | (`Return | `Handler | `Tail), Some body ->
          if not (Poly.equal context `Tail)
          then st.raising_calls <- Var.Set.add x st.raising_calls;
          if Var.equal f g
          then [ Let (x, Apply { f = body; args; exact; yielding }) ]
          else
            (* The body is only in scope where the function is: get
               it from the wrapper *)
            let f' = Var.fork f in
            [ Let (f', Prim (Extern ("%caml_raising_body", None), [ Pv f ]))
            ; Let (x, Apply { f = f'; args; exact; yielding })
            ])
  | None -> [ Let (x, Apply { f; args; exact; yielding }) ]

(* A wrapper which calls [callee] *)
let wrapper st params cloc callee =
  let params' = List.map ~f:Var.fork params in
  let res = Var.fresh () in
  let pc = st.free_pc in
  st.free_pc <- pc + 1;
  st.new_blocks <-
    ( pc
    , { params = []
      ; body =
          [ Let
              (res, Apply { f = callee; args = params'; exact = true; yielding = Unknown })
          ]
      ; branch = Return res
      } )
    :: st.new_blocks;
  st.raising_calls <- Var.Set.add res st.raising_calls;
  Closure (params', (pc, []), cloc)

(* The wrappers are given their bodies after a whole group of
   closures, which may be mutually recursive (an event may occur
   between two closures of a group, see [Generate.collect_closures]).
   The rewritten instructions [acc] are in reverse order, as are
   [closures] and [setters]. *)
let rec rewrite_body plan st l closures setters acc =
  let flush acc = setters @ closures @ acc in
  match l with
  | (Let (g, Closure (params, cont, cloc)) as i) :: rem -> (
      match
        Var.Hashtbl.find_opt plan.bodies g, Var.Hashtbl.find_opt plan.throw_wrappers g
      with
      | Some body, _ ->
          let setters =
            if Var.Hashtbl.mem plan.body_props g
            then
              Let
                ( Var.fresh ()
                , Prim (Extern ("%caml_set_raising_body", None), [ Pv g; Pv body ]) )
              :: setters
            else setters
          in
          rewrite_body
            plan
            st
            rem
            (Let (g, wrapper st params cloc body)
            :: Let (body, Closure (params, cont, cloc))
            :: closures)
            setters
            acc
      | None, Some g' ->
          rewrite_body
            plan
            st
            rem
            (Let (g', wrapper st params cloc g) :: i :: closures)
            setters
            acc
      | None, None -> rewrite_body plan st rem (i :: closures) setters acc)
  | (Event _ as i) :: (Let (_, Closure _) :: _ as rem) ->
      rewrite_body plan st rem (i :: closures) setters acc
  | Let (x, Apply { f; args; exact; yielding }) :: rem ->
      rewrite_body
        plan
        st
        rem
        []
        []
        (List.rev_append (rewrite_call plan st x f args exact yielding) (flush acc))
  | i :: rem -> rewrite_body plan st rem [] [] (i :: flush acc)
  | [] -> List.rev (flush acc)

(* Redirect calls to raising functions and wrap raising functions.
   Returns the variables bound to the result of a raising call. *)
let rewrite (p : program) plan =
  let st = { raising_calls = Var.Set.empty; free_pc = p.free_pc; new_blocks = [] } in
  (* Only the blocks containing calls to raising functions or wrapped
     functions are changed *)
  let wrapped g =
    Var.Hashtbl.mem plan.bodies g || Var.Hashtbl.mem plan.throw_wrappers g
  in
  let blocks =
    Addr.Map.fold
      (fun pc block blocks ->
        if
          Addr.Hashtbl.mem plan.call_blocks pc
          || List.exists block.body ~f:(fun i ->
              match i with
              | Let (g, Closure _) -> wrapped g
              | _ -> false)
        then
          Addr.Map.add
            pc
            { block with body = rewrite_body plan st block.body [] [] [] }
            blocks
        else blocks)
      p.blocks
      p.blocks
  in
  let blocks =
    List.fold_left
      ~f:(fun blocks (pc, block) -> Addr.Map.add pc block blocks)
      ~init:blocks
      st.new_blocks
  in
  { p with blocks; free_pc = st.free_pc }, st.raising_calls

let f ~in_cps ~trampolined_calls p info =
  let t = Timer.make () in
  let call_info =
    Call_graph_analysis.f
      ~wrappable:(fun _ ->
        (* With double translation, a wrapper gets the CPS version of
           the function, if any ([caml_cps_closure]). With CPS, the
           functions called through closures are in CPS. *)
        match Config.effects () with
        | `Disabled | `Double_translation -> true
        | `Cps | `Jspi | `Native -> false)
      p
      info
  in
  let cold = cold_exceptions ~info p in
  let cold_raises = cold_raises ~cold p in
  let raising, known_calls =
    raising_functions ~in_cps ~trampolined_calls ~cold p info call_info
  in
  let plan = plan p call_info raising known_calls in
  let p, raising_calls =
    if Var.Hashtbl.length raising = 0 then p, Var.Set.empty else rewrite p plan
  in
  let raising_funcs =
    Var.Hashtbl.fold
      (fun f () s ->
        Var.Set.add
          (match Var.Hashtbl.find_opt plan.bodies f with
          | Some body -> body
          | None -> f)
          s)
      raising
      Var.Set.empty
  in
  if stats ()
  then
    Format.eprintf
      "Stats - raising calls: %d raising functions (%d wrapped, %d with a throwing \
       wrapper), %d raising calls, %d cold raises@."
      (Var.Set.cardinal raising_funcs)
      (Var.Hashtbl.length plan.bodies)
      (Var.Hashtbl.length plan.throw_wrappers)
      (Var.Set.cardinal raising_calls)
      (Var.Set.cardinal cold_raises);
  if times () then Format.eprintf "  raising calls: %a@." Timer.print t;
  Code.invariant p;
  p, { raising_funcs; raising_calls; cold_raises }
