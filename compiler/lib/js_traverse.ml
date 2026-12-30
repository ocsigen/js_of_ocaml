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

open! Stdlib
open Javascript

class type mapper = object
  method loc : Javascript.location -> Javascript.location

  method parse_info : Parse_info.t -> Parse_info.t

  method expression : Javascript.expression -> Javascript.expression

  method expression_o : Javascript.expression option -> Javascript.expression option

  method switch_case : Javascript.expression -> Javascript.expression

  method block : Javascript.statement_list -> Javascript.statement_list

  method fun_decl : Javascript.function_declaration -> Javascript.function_declaration

  method class_decl : Javascript.class_declaration -> Javascript.class_declaration

  method class_element : Javascript.class_element -> Javascript.class_element

  method initialiser :
       Javascript.expression * Javascript.location
    -> Javascript.expression * Javascript.location

  method initialiser_o :
       (Javascript.expression * Javascript.location) option
    -> (Javascript.expression * Javascript.location) option

  method for_binding :
       Javascript.variable_declaration_kind
    -> Javascript.for_binding
    -> Javascript.for_binding

  method binding_property : Javascript.binding_property -> Javascript.binding_property

  method variable_declaration :
       Javascript.variable_declaration_kind
    -> Javascript.variable_declaration
    -> Javascript.variable_declaration

  method statement : Javascript.statement -> Javascript.statement

  method statement_o :
       (Javascript.statement * Javascript.location) option
    -> (Javascript.statement * Javascript.location) option

  method statements : Javascript.statement_list -> Javascript.statement_list

  method formal_parameter_list :
    Javascript.formal_parameter_list -> Javascript.formal_parameter_list

  method ident : Javascript.ident -> Javascript.ident

  method program : Javascript.program -> Javascript.program

  method function_body : statement_list -> statement_list

  method import : import -> import

  method export : export -> export
end

(* generic js ast walk/map *)
(* The methods of this class return their argument unchanged
   (physically) when nothing changed below it, rather than building a
   copy. Most passes only modify a small part of the program: this
   way, we do not allocate a whole new copy of the program, which
   would get promoted to the major heap, each time we traverse it. *)
class map : mapper =
  object (m)
    method loc l =
      match l with
      | N | U -> l
      | Pi x ->
          let x' = m#parse_info x in
          if phys_equal x' x then l else Pi x'

    method parse_info i = i

    method ident i =
      match i with
      | V _ -> i
      | S { name; var; loc } ->
          let loc' = m#loc loc in
          if phys_equal loc' loc then i else S { name; var; loc = loc' }

    method private early_error ({ reason; loc } as x) =
      let loc' = m#parse_info loc in
      if phys_equal loc' loc then x else { reason; loc = loc' }

    method private statement_loc ((s, loc) as x) =
      let s' = m#statement s in
      let loc' = m#loc loc in
      if phys_equal s' s && phys_equal loc' loc then x else s', loc'

    method statements l = List.map_sharing l ~f:(fun x -> m#statement_loc x)

    method variable_declaration _ x =
      match x with
      | DeclIdent (id, eo) ->
          let id' = m#ident id in
          let eo' = m#initialiser_o eo in
          if phys_equal id' id && phys_equal eo' eo then x else DeclIdent (id', eo')
      | DeclPattern (p, i) ->
          let p' = m#binding_pattern p in
          let i' = m#initialiser i in
          if phys_equal p' p && phys_equal i' i then x else DeclPattern (p', i')

    method for_binding _ x = m#binding x

    method formal_parameter_list ({ list; rest } as x) =
      let list' = List.map_sharing list ~f:m#param in
      let rest' = Option.map_sharing rest ~f:m#binding in
      if phys_equal list' list && phys_equal rest' rest
      then x
      else { list = list'; rest = rest' }

    method private property_name x =
      match x with
      | PNI _ | PNS _ | PNN _ -> x
      | PComputed e ->
          let e' = m#expression e in
          if phys_equal e' e then x else PComputed e'

    method fun_decl ((k, params, body, nid) as x) =
      let params' = m#formal_parameter_list params in
      let body' = m#function_body body in
      let nid' = m#loc nid in
      if phys_equal params' params && phys_equal body' body && phys_equal nid' nid
      then x
      else k, params', body', nid'

    method class_decl x =
      let decorators = List.map_sharing x.decorators ~f:m#expression in
      let extends = Option.map_sharing x.extends ~f:m#expression in
      let body = List.map_sharing x.body ~f:m#class_element in
      if
        phys_equal decorators x.decorators
        && phys_equal extends x.extends
        && phys_equal body x.body
      then x
      else { decorators; extends; body }

    method class_element x =
      match x with
      | CEMethod (d, s, n, meth) ->
          let d' = List.map_sharing d ~f:m#expression in
          let n' = m#class_element_name n in
          let meth' = m#method_ meth in
          if phys_equal d' d && phys_equal n' n && phys_equal meth' meth
          then x
          else CEMethod (d', s, n', meth')
      | CEField (d, s, n, i) ->
          let d' = List.map_sharing d ~f:m#expression in
          let n' = m#class_element_name n in
          let i' = m#initialiser_o i in
          if phys_equal d' d && phys_equal n' n && phys_equal i' i
          then x
          else CEField (d', s, n', i')
      | CEAccessor (d, s, n, i) ->
          let d' = List.map_sharing d ~f:m#expression in
          let n' = m#class_element_name n in
          let i' = m#initialiser_o i in
          if phys_equal d' d && phys_equal n' n && phys_equal i' i
          then x
          else CEAccessor (d', s, n', i')
      | CEStaticBLock b ->
          let b' = m#block b in
          if phys_equal b' b then x else CEStaticBLock b'

    method private class_element_name x =
      match x with
      | PropName n ->
          let n' = m#property_name n in
          if phys_equal n' n then x else PropName n'
      | PrivName _ -> x

    method block l = m#statements l

    method private for_in_binding e1 =
      match e1 with
      | Left e ->
          let e' = m#expression e in
          if phys_equal e' e then e1 else Left e'
      | Right (k, d) ->
          let d' = m#for_binding k d in
          if phys_equal d' d then e1 else Right (k, d')

    method private switch_clause ((e, s) as x) =
      let e' = m#switch_case e in
      let s' = m#statements s in
      if phys_equal e' e && phys_equal s' s then x else e', s'

    method statement s =
      match s with
      | Block b ->
          let b' = m#block b in
          if phys_equal b' b then s else Block b'
      | Variable_statement (k, l) ->
          let l' = List.map_sharing l ~f:(m#variable_declaration k) in
          if phys_equal l' l then s else Variable_statement (k, l')
      | Function_declaration (id, fun_decl) ->
          let id' = m#ident id in
          let fun_decl' = m#fun_decl fun_decl in
          if phys_equal id' id && phys_equal fun_decl' fun_decl
          then s
          else Function_declaration (id', fun_decl')
      | Class_declaration (id, cl_decl) ->
          let id' = m#ident id in
          let cl_decl' = m#class_decl cl_decl in
          if phys_equal id' id && phys_equal cl_decl' cl_decl
          then s
          else Class_declaration (id', cl_decl')
      | Empty_statement | Debugger_statement -> s
      | Expression_statement e ->
          let e' = m#expression e in
          if phys_equal e' e then s else Expression_statement e'
      | If_statement (e, body, sopt) ->
          let e' = m#expression e in
          let body' = m#statement_loc body in
          let sopt' = m#statement_o sopt in
          if phys_equal e' e && phys_equal body' body && phys_equal sopt' sopt
          then s
          else If_statement (e', body', sopt')
      | Do_while_statement (body, e) ->
          let body' = m#statement_loc body in
          let e' = m#expression e in
          if phys_equal body' body && phys_equal e' e
          then s
          else Do_while_statement (body', e')
      | While_statement (e, body) ->
          let e' = m#expression e in
          let body' = m#statement_loc body in
          if phys_equal e' e && phys_equal body' body
          then s
          else While_statement (e', body')
      | For_statement (e1, e2, e3, body) ->
          let e1' =
            match e1 with
            | Left o ->
                let o' = m#expression_o o in
                if phys_equal o' o then e1 else Left o'
            | Right (k, l) ->
                let l' = List.map_sharing l ~f:(fun d -> m#variable_declaration k d) in
                if phys_equal l' l then e1 else Right (k, l')
          in
          let e2' = m#expression_o e2 in
          let e3' = m#expression_o e3 in
          let body' = m#statement_loc body in
          if
            phys_equal e1' e1
            && phys_equal e2' e2
            && phys_equal e3' e3
            && phys_equal body' body
          then s
          else For_statement (e1', e2', e3', body')
      | ForIn_statement (e1, e2, body) ->
          let e1' = m#for_in_binding e1 in
          let e2' = m#expression e2 in
          let body' = m#statement_loc body in
          if phys_equal e1' e1 && phys_equal e2' e2 && phys_equal body' body
          then s
          else ForIn_statement (e1', e2', body')
      | ForOf_statement (e1, e2, body) ->
          let e1' = m#for_in_binding e1 in
          let e2' = m#expression e2 in
          let body' = m#statement_loc body in
          if phys_equal e1' e1 && phys_equal e2' e2 && phys_equal body' body
          then s
          else ForOf_statement (e1', e2', body')
      | ForAwaitOf_statement (e1, e2, body) ->
          let e1' = m#for_in_binding e1 in
          let e2' = m#expression e2 in
          let body' = m#statement_loc body in
          if phys_equal e1' e1 && phys_equal e2' e2 && phys_equal body' body
          then s
          else ForAwaitOf_statement (e1', e2', body')
      | Continue_statement _ | Break_statement _ -> s
      | Return_statement (e, loc) ->
          let e' = m#expression_o e in
          let loc' = m#loc loc in
          if phys_equal e' e && phys_equal loc' loc then s else Return_statement (e', loc')
      | Labelled_statement (l, body) ->
          let body' = m#statement_loc body in
          if phys_equal body' body then s else Labelled_statement (l, body')
      | Throw_statement e ->
          let e' = m#expression e in
          if phys_equal e' e then s else Throw_statement e'
      | Switch_statement (e, l, def, l') ->
          let e' = m#expression e in
          let l_ = List.map_sharing l ~f:(fun c -> m#switch_clause c) in
          let def' = Option.map_sharing def ~f:(fun l -> m#statements l) in
          let l'_ = List.map_sharing l' ~f:(fun c -> m#switch_clause c) in
          if
            phys_equal e' e && phys_equal l_ l && phys_equal def' def && phys_equal l'_ l'
          then s
          else Switch_statement (e', l_, def', l'_)
      | Try_statement (b, catch, final) ->
          let b' = m#block b in
          let catch' =
            Option.map_sharing catch ~f:(fun ((id, b) as x) ->
                let id' = Option.map_sharing ~f:m#param id in
                let b' = m#block b in
                if phys_equal id' id && phys_equal b' b then x else id', b')
          in
          let final' = Option.map_sharing final ~f:(fun s -> m#block s) in
          if phys_equal b' b && phys_equal catch' catch && phys_equal final' final
          then s
          else Try_statement (b', catch', final')
      | With_statement (e, body) ->
          let e' = m#expression e in
          let body' = m#statement_loc body in
          if phys_equal e' e && phys_equal body' body
          then s
          else With_statement (e', body')
      | Import (import, loc) ->
          let import' = m#import import in
          let loc' = m#parse_info loc in
          if phys_equal import' import && phys_equal loc' loc
          then s
          else Import (import', loc')
      | Export (export, loc) ->
          let export' = m#export export in
          let loc' = m#parse_info loc in
          if phys_equal export' export && phys_equal loc' loc
          then s
          else Export (export', loc')

    method import ({ from; kind; withClause } as x) =
      let kind' =
        match kind with
        | Source i ->
            let i' = m#ident i in
            if phys_equal i' i then kind else Source i'
        | DeferNamespace i ->
            let i' = m#ident i in
            if phys_equal i' i then kind else DeferNamespace i'
        | Namespace (iopt, i) ->
            let iopt' = Option.map_sharing ~f:m#ident iopt in
            let i' = m#ident i in
            if phys_equal iopt' iopt && phys_equal i' i
            then kind
            else Namespace (iopt', i')
        | Named (iopt, l) ->
            let iopt' = Option.map_sharing ~f:m#ident iopt in
            let l' =
              List.map_sharing l ~f:(fun ((s, id) as x) ->
                  let id' = m#ident id in
                  if phys_equal id' id then x else s, id')
            in
            if phys_equal iopt' iopt && phys_equal l' l then kind else Named (iopt', l')
        | Default import_default ->
            let import_default' = m#ident import_default in
            if phys_equal import_default' import_default
            then kind
            else Default import_default'
        | SideEffect -> kind
      in
      if phys_equal kind' kind then x else { from; kind = kind'; withClause }

    method export e =
      match e with
      | ExportVar (k, l) -> (
          match m#statement (Variable_statement (k, l)) with
          | Variable_statement (k', l') ->
              if phys_equal k' k && phys_equal l' l then e else ExportVar (k', l')
          | _ -> assert false)
      | ExportFun (id, f) -> (
          match m#statement (Function_declaration (id, f)) with
          | Function_declaration (id', f') ->
              if phys_equal id' id && phys_equal f' f then e else ExportFun (id', f')
          | _ -> assert false)
      | ExportClass (id, f) -> (
          match m#statement (Class_declaration (id, f)) with
          | Class_declaration (id', f') ->
              if phys_equal id' id && phys_equal f' f then e else ExportClass (id', f')
          | _ -> assert false)
      | ExportNames l ->
          let l' =
            List.map_sharing l ~f:(fun ((id, s) as x) ->
                match m#expression (EVar id) with
                | EVar id' -> if phys_equal id' id then x else id', s
                | _ -> assert false)
          in
          if phys_equal l' l then e else ExportNames l'
      | ExportDefaultFun (Some id, decl) -> (
          match m#statement (Function_declaration (id, decl)) with
          | Function_declaration (id', decl') ->
              if phys_equal id' id && phys_equal decl' decl
              then e
              else ExportDefaultFun (Some id', decl')
          | _ -> assert false)
      | ExportDefaultFun (None, decl) -> (
          match m#expression (EFun (None, decl)) with
          | EFun (None, decl') ->
              if phys_equal decl' decl then e else ExportDefaultFun (None, decl')
          | _ -> assert false)
      | ExportDefaultClass (Some id, decl) -> (
          match m#statement (Class_declaration (id, decl)) with
          | Class_declaration (id', decl') ->
              if phys_equal id' id && phys_equal decl' decl
              then e
              else ExportDefaultClass (Some id', decl')
          | _ -> assert false)
      | ExportDefaultClass (None, decl) -> (
          match m#expression (EClass (None, decl)) with
          | EClass (None, decl') ->
              if phys_equal decl' decl then e else ExportDefaultClass (None, decl')
          | _ -> assert false)
      | ExportDefaultExpression x ->
          let x' = m#expression x in
          if phys_equal x' x then e else ExportDefaultExpression x'
      | ExportFrom _ -> e
      | CoverExportFrom x ->
          let x' = m#early_error x in
          if phys_equal x' x then e else CoverExportFrom x'

    method statement_o x = Option.map_sharing x ~f:(fun s -> m#statement_loc s)

    method switch_case e = m#expression e

    method private argument a =
      match a with
      | Arg e ->
          let e' = m#expression e in
          if phys_equal e' e then a else Arg e'
      | ArgSpread e ->
          let e' = m#expression e in
          if phys_equal e' e then a else ArgSpread e'

    method private template l =
      List.map_sharing l ~f:(fun x ->
          match x with
          | TStr _ -> x
          | TExp e ->
              let e' = m#expression e in
              if phys_equal e' e then x else TExp e')

    method private assignment_target_element x =
      match x with
      | TargetElementHole -> x
      | TargetElementId (i, e) ->
          let i' = m#ident i in
          let e' = m#initialiser_o e in
          if phys_equal i' i && phys_equal e' e then x else TargetElementId (i', e')
      | TargetElement e ->
          let e' = m#expression e in
          if phys_equal e' e then x else TargetElement e'
      | TargetElementSpread e ->
          let e' = m#expression e in
          if phys_equal e' e then x else TargetElementSpread e'

    method private assignment_target_property x =
      match x with
      | TargetPropertyId (Prop_and_ident i, e) ->
          let i' = m#ident i in
          let e' = m#initialiser_o e in
          if phys_equal i' i && phys_equal e' e
          then x
          else TargetPropertyId (Prop_and_ident i', e')
      | TargetProperty (n, e, i) ->
          let n' = m#property_name n in
          let e' = m#expression e in
          let i' = m#initialiser_o i in
          if phys_equal n' n && phys_equal e' e && phys_equal i' i
          then x
          else TargetProperty (n', e', i')
      | TargetPropertyMethod (n, meth) ->
          let n' = m#property_name n in
          let meth' = m#method_ meth in
          if phys_equal n' n && phys_equal meth' meth
          then x
          else TargetPropertyMethod (n', meth')
      | TargetPropertySpread e ->
          let e' = m#expression e in
          if phys_equal e' e then x else TargetPropertySpread e'

    method private element x =
      match x with
      | ElementHole -> x
      | Element e ->
          let e' = m#expression e in
          if phys_equal e' e then x else Element e'
      | ElementSpread e ->
          let e' = m#expression e in
          if phys_equal e' e then x else ElementSpread e'

    method private property p =
      match p with
      | Property (i, e) ->
          let i' = m#property_name i in
          let e' = m#expression e in
          if phys_equal i' i && phys_equal e' e then p else Property (i', e')
      | PropertyMethod (n, x) ->
          let n' = m#property_name n in
          let x' = m#method_ x in
          if phys_equal n' n && phys_equal x' x then p else PropertyMethod (n', x')
      | PropertySpread e ->
          let e' = m#expression e in
          if phys_equal e' e then p else PropertySpread e'
      | CoverInitializedName (e, a, b) ->
          let e' = m#early_error e in
          if phys_equal e' e then p else CoverInitializedName (e', a, b)

    method expression x =
      match x with
      | ESeq (e1, e2) ->
          let e1' = m#expression e1 in
          let e2' = m#expression e2 in
          if phys_equal e1' e1 && phys_equal e2' e2 then x else ESeq (e1', e2')
      | ECond (e1, e2, e3) ->
          let e1' = m#expression e1 in
          let e2' = m#expression e2 in
          let e3' = m#expression e3 in
          if phys_equal e1' e1 && phys_equal e2' e2 && phys_equal e3' e3
          then x
          else ECond (e1', e2', e3')
      | EBin (b, e1, e2) ->
          let e1' = m#expression e1 in
          let e2' = m#expression e2 in
          if phys_equal e1' e1 && phys_equal e2' e2 then x else EBin (b, e1', e2')
      | EAssignTarget t -> (
          match t with
          | ArrayTarget l ->
              let l' = List.map_sharing l ~f:(fun e -> m#assignment_target_element e) in
              if phys_equal l' l then x else EAssignTarget (ArrayTarget l')
          | ObjectTarget l ->
              let l' = List.map_sharing l ~f:(fun p -> m#assignment_target_property p) in
              if phys_equal l' l then x else EAssignTarget (ObjectTarget l'))
      | EUn (b, e1) ->
          let e1' = m#expression e1 in
          if phys_equal e1' e1 then x else EUn (b, e1')
      | ECallTemplate (e1, t, loc) ->
          let e1' = m#expression e1 in
          let t' = m#template t in
          let loc' = m#loc loc in
          if phys_equal e1' e1 && phys_equal t' t && phys_equal loc' loc
          then x
          else ECallTemplate (e1', t', loc')
      | ECall (e1, ak, e2, loc) ->
          let e1' = m#expression e1 in
          let e2' = List.map_sharing e2 ~f:m#argument in
          let loc' = m#loc loc in
          if phys_equal e1' e1 && phys_equal e2' e2 && phys_equal loc' loc
          then x
          else ECall (e1', ak, e2', loc')
      | EAccess (e1, ak, e2) ->
          let e1' = m#expression e1 in
          let e2' = m#expression e2 in
          if phys_equal e1' e1 && phys_equal e2' e2 then x else EAccess (e1', ak, e2')
      | EDot (e1, ak, id) ->
          let e1' = m#expression e1 in
          if phys_equal e1' e1 then x else EDot (e1', ak, id)
      | EDotPrivate (e1, ak, id) ->
          let e1' = m#expression e1 in
          if phys_equal e1' e1 then x else EDotPrivate (e1', ak, id)
      | ENew (e1, args, loc) ->
          let e1' = m#expression e1 in
          let args' =
            Option.map_sharing args ~f:(fun l -> List.map_sharing l ~f:m#argument)
          in
          let loc' = m#loc loc in
          if phys_equal e1' e1 && phys_equal args' args && phys_equal loc' loc
          then x
          else ENew (e1', args', loc')
      | EVar v ->
          let v' = m#ident v in
          if phys_equal v' v then x else EVar v'
      | EFun (idopt, fun_decl) ->
          let idopt' = Option.map_sharing ~f:m#ident idopt in
          let fun_decl' = m#fun_decl fun_decl in
          if phys_equal idopt' idopt && phys_equal fun_decl' fun_decl
          then x
          else EFun (idopt', fun_decl')
      | EClass (id, cl_decl) ->
          let id' = Option.map_sharing ~f:m#ident id in
          let cl_decl' = m#class_decl cl_decl in
          if phys_equal id' id && phys_equal cl_decl' cl_decl
          then x
          else EClass (id', cl_decl')
      | EArrow (fun_decl, consise, k) ->
          let fun_decl' = m#fun_decl fun_decl in
          if phys_equal fun_decl' fun_decl then x else EArrow (fun_decl', consise, k)
      | EArr l ->
          let l' = List.map_sharing l ~f:(fun e -> m#element e) in
          if phys_equal l' l then x else EArr l'
      | EObj l ->
          let l' = List.map_sharing l ~f:(fun p -> m#property p) in
          if phys_equal l' l then x else EObj l'
      | EStr _ | EBool _ | ENum _ | ERegexp _ -> x
      | ETemplate t ->
          let t' = m#template t in
          if phys_equal t' t then x else ETemplate t'
      | EYield { delegate; expr } ->
          let expr' = m#expression_o expr in
          if phys_equal expr' expr then x else EYield { delegate; expr = expr' }
      | EPrivName _ -> x
      | CoverParenthesizedExpressionAndArrowParameterList e ->
          let e' = m#early_error e in
          if phys_equal e' e
          then x
          else CoverParenthesizedExpressionAndArrowParameterList e'
      | CoverCallExpressionAndAsyncArrowHead e ->
          let e' = m#early_error e in
          if phys_equal e' e then x else CoverCallExpressionAndAsyncArrowHead e'

    method private method_ x =
      match x with
      | MethodSet fun_decl ->
          let fun_decl' = m#fun_decl fun_decl in
          if phys_equal fun_decl' fun_decl then x else MethodSet fun_decl'
      | MethodGet fun_decl ->
          let fun_decl' = m#fun_decl fun_decl in
          if phys_equal fun_decl' fun_decl then x else MethodGet fun_decl'
      | Method fun_decl ->
          let fun_decl' = m#fun_decl fun_decl in
          if phys_equal fun_decl' fun_decl then x else Method fun_decl'

    method private param p = m#binding_element p

    method private binding_element ((b, e) as x) =
      let b' = m#binding b in
      let e' = m#initialiser_o e in
      if phys_equal b' b && phys_equal e' e then x else b', e'

    method private binding x =
      match x with
      | BindingIdent i ->
          let i' = m#ident i in
          if phys_equal i' i then x else BindingIdent i'
      | BindingPattern p ->
          let p' = m#binding_pattern p in
          if phys_equal p' p then x else BindingPattern p'

    method private binding_pattern x =
      match x with
      | ObjectBinding { list; rest } ->
          let list' = List.map_sharing list ~f:m#binding_property in
          let rest' = Option.map_sharing rest ~f:m#ident in
          if phys_equal list' list && phys_equal rest' rest
          then x
          else ObjectBinding { list = list'; rest = rest' }
      | ArrayBinding { list; rest } ->
          let list' = List.map_sharing list ~f:m#binding_array_elt in
          let rest' = Option.map_sharing rest ~f:m#binding in
          if phys_equal list' list && phys_equal rest' rest
          then x
          else ArrayBinding { list = list'; rest = rest' }

    method private binding_array_elt x =
      Option.map_sharing x ~f:(fun e -> m#binding_element e)

    method binding_property x =
      match x with
      | Prop_binding (i, e) ->
          let i' = m#property_name i in
          let e' = m#binding_element e in
          if phys_equal i' i && phys_equal e' e then x else Prop_binding (i', e')
      | Prop_ident (Prop_and_ident i, e) ->
          let i' = m#ident i in
          let e' = m#initialiser_o e in
          if phys_equal i' i && phys_equal e' e
          then x
          else Prop_ident (Prop_and_ident i', e')

    method expression_o x = Option.map_sharing x ~f:(fun e -> m#expression e)

    method initialiser ((e, loc) as x) =
      let e' = m#expression e in
      let loc' = m#loc loc in
      if phys_equal e' e && phys_equal loc' loc then x else e', loc'

    method initialiser_o x = Option.map_sharing x ~f:(fun i -> m#initialiser i)

    method program x = m#statements x

    method function_body x = m#statements x
  end

class type iterator = object
  method fun_decl : Javascript.function_declaration -> unit

  method class_decl : Javascript.class_declaration -> unit

  method class_element : Javascript.class_element -> unit

  method early_error : Javascript.early_error -> unit

  method expression : Javascript.expression -> unit

  method expression_o : Javascript.expression option -> unit

  method switch_case : Javascript.expression -> unit

  method block : Javascript.statement_list -> unit

  method initialiser : Javascript.expression * Javascript.location -> unit

  method initialiser_o : (Javascript.expression * Javascript.location) option -> unit

  method for_binding :
    Javascript.variable_declaration_kind -> Javascript.for_binding -> unit

  method variable_declaration :
    Javascript.variable_declaration_kind -> Javascript.variable_declaration -> unit

  method statement : Javascript.statement -> unit

  method statement_o : (Javascript.statement * Javascript.location) option -> unit

  method statements : Javascript.statement_list -> unit

  method formal_parameter_list : Javascript.formal_parameter_list -> unit

  method ident : Javascript.ident -> unit

  method program : Javascript.program -> unit

  method function_body : Javascript.statement_list -> unit

  method import : import -> unit

  method export : export -> unit
end

(* generic js ast iterator *)
class iter : iterator =
  object (m)
    method ident _ = ()

    method early_error _ = ()

    method block l = m#statements l

    method statements l = List.iter l ~f:(fun (s, _) -> m#statement s)

    method variable_declaration _ x =
      match x with
      | DeclIdent (id, eo) ->
          m#ident id;
          m#initialiser_o eo
      | DeclPattern (p, (e, (_ : location))) ->
          m#binding_pattern p;
          m#expression e

    method for_binding _ x = m#binding x

    method formal_parameter_list { list; rest } =
      List.iter list ~f:m#param;
      Option.iter rest ~f:m#binding

    method private property_name x =
      match x with
      | PNI _ | PNS _ | PNN _ -> ()
      | PComputed e -> m#expression e

    method fun_decl (_k, params, body, _loc) =
      m#formal_parameter_list params;
      m#function_body body

    method class_decl x =
      List.iter x.decorators ~f:m#expression;
      Option.iter x.extends ~f:m#expression;
      List.iter x.body ~f:m#class_element

    method class_element x =
      match x with
      | CEMethod (decorators, _static, name, x) ->
          List.iter decorators ~f:m#expression;
          m#class_element_name name;
          m#method_ x
      | CEField (decorators, _static, n, i) ->
          List.iter decorators ~f:m#expression;
          m#class_element_name n;
          m#initialiser_o i
      | CEAccessor (decorators, _static, n, i) ->
          List.iter decorators ~f:m#expression;
          m#class_element_name n;
          m#initialiser_o i
      | CEStaticBLock b -> m#block b

    method private class_element_name x =
      match x with
      | PropName n -> m#property_name n
      | PrivName (Utf8 _) -> ()

    method statement s =
      match s with
      | Block b -> m#block b
      | Variable_statement (k, l) -> List.iter l ~f:(m#variable_declaration k)
      | Function_declaration (id, fun_decl) ->
          m#ident id;
          m#fun_decl fun_decl
      | Class_declaration (id, cl_decl) ->
          m#ident id;
          m#class_decl cl_decl
      | Empty_statement -> ()
      | Debugger_statement -> ()
      | Expression_statement e -> m#expression e
      | If_statement (e, (s, _), sopt) ->
          m#expression e;
          m#statement s;
          m#statement_o sopt
      | Do_while_statement ((s, _), e) ->
          m#statement s;
          m#expression e
      | While_statement (e, (s, _)) ->
          m#expression e;
          m#statement s
      | For_statement (e1, e2, e3, (s, _)) ->
          (match e1 with
          | Left o -> m#expression_o o
          | Right (k, l) -> List.iter l ~f:(fun d -> m#variable_declaration k d));
          m#expression_o e2;
          m#expression_o e3;
          m#statement s
      | ForIn_statement (e1, e2, (s, _)) ->
          (match e1 with
          | Left e -> m#expression e
          | Right (k, d) -> m#for_binding k d);

          m#expression e2;
          m#statement s
      | ForOf_statement (e1, e2, (s, _)) ->
          (match e1 with
          | Left e -> m#expression e
          | Right (k, d) -> m#for_binding k d);
          m#expression e2;
          m#statement s
      | ForAwaitOf_statement (e1, e2, (s, _)) ->
          (match e1 with
          | Left e -> m#expression e
          | Right (k, d) -> m#for_binding k d);
          m#expression e2;
          m#statement s
      | Continue_statement _ -> ()
      | Break_statement _ -> ()
      | Return_statement (e, _) -> m#expression_o e
      | Labelled_statement (_, (s, _)) -> m#statement s
      | Throw_statement e -> m#expression e
      | Switch_statement (e, l, def, l') ->
          m#expression e;
          List.iter l ~f:(fun (e, s) ->
              m#switch_case e;
              m#statements s);
          (match def with
          | None -> ()
          | Some l -> m#statements l);
          List.iter l' ~f:(fun (e, s) ->
              m#switch_case e;
              m#statements s)
      | Try_statement (b, catch, final) -> (
          m#block b;
          (match catch with
          | None -> ()
          | Some (id, b) ->
              Option.iter ~f:m#param id;
              m#block b);
          match final with
          | None -> ()
          | Some s -> m#block s)
      | With_statement (e, (s, _)) ->
          m#expression e;
          m#statement s
      | Import (x, _loc) -> m#import x
      | Export (x, _loc) -> m#export x

    method import { from = _; kind; withClause = _ } =
      match kind with
      | Source i | DeferNamespace i -> m#ident i
      | Namespace (iopt, i) ->
          Option.iter ~f:m#ident iopt;
          m#ident i
      | Named (iopt, l) ->
          Option.iter ~f:m#ident iopt;
          List.iter ~f:(fun (_, id) -> m#ident id) l
      | Default import_default -> m#ident import_default
      | SideEffect -> ()

    method export e =
      match e with
      | ExportVar (k, l) -> m#statement (Variable_statement (k, l))
      | ExportFun (id, f) -> m#statement (Function_declaration (id, f))
      | ExportClass (id, f) -> m#statement (Class_declaration (id, f))
      | ExportNames l -> List.iter ~f:(fun (id, _) -> m#ident id) l
      | ExportDefaultFun (Some id, decl) -> m#statement (Function_declaration (id, decl))
      | ExportDefaultFun (None, decl) -> m#expression (EFun (None, decl))
      | ExportDefaultClass (Some id, decl) -> m#statement (Class_declaration (id, decl))
      | ExportDefaultClass (None, decl) -> m#expression (EClass (None, decl))
      | ExportDefaultExpression e -> m#expression e
      | ExportFrom { from = _; kind = _; withClause = _ } -> ()
      | CoverExportFrom e -> m#early_error e

    method statement_o x =
      match x with
      | None -> ()
      | Some (s, _) -> m#statement s

    method switch_case e = m#expression e

    method private argument a =
      match a with
      | Arg e -> m#expression e
      | ArgSpread e -> m#expression e

    method private template l =
      List.iter l ~f:(function
        | TStr _ -> ()
        | TExp e -> m#expression e)

    method expression x =
      match x with
      | ESeq (e1, e2) ->
          m#expression e1;
          m#expression e2
      | ECond (e1, e2, e3) ->
          m#expression e1;
          m#expression e2;
          m#expression e3
      | EBin (_, e1, e2) ->
          m#expression e1;
          m#expression e2
      | EAssignTarget x -> (
          match x with
          | ArrayTarget l ->
              List.iter l ~f:(function
                | TargetElementHole -> ()
                | TargetElementId (i, e) ->
                    m#ident i;
                    m#initialiser_o e
                | TargetElement e -> m#expression e
                | TargetElementSpread e -> m#expression e)
          | ObjectTarget l ->
              List.iter l ~f:(function
                | TargetPropertyId (Prop_and_ident i, e) ->
                    m#ident i;
                    m#initialiser_o e
                | TargetProperty (n, e, i) ->
                    m#property_name n;
                    m#expression e;
                    m#initialiser_o i
                | TargetPropertyMethod (n, x) ->
                    m#property_name n;
                    m#method_ x
                | TargetPropertySpread e -> m#expression e))
      | EUn (_, e1) -> m#expression e1
      | ECall (e1, _ak, e2, _) ->
          m#expression e1;
          List.iter e2 ~f:m#argument
      | ECallTemplate (e1, a, _) ->
          m#expression e1;
          m#template a
      | EAccess (e1, _ak, e2) ->
          m#expression e1;
          m#expression e2
      | EDot (e1, _ak, _) -> m#expression e1
      | EDotPrivate (e1, _, _) -> m#expression e1
      | ENew (e1, Some args, _) ->
          m#expression e1;
          List.iter args ~f:m#argument
      | ENew (e1, None, _) -> m#expression e1
      | EVar v -> m#ident v
      | EFun (idopt, fun_decl) ->
          (match idopt with
          | None -> ()
          | Some i -> m#ident i);
          m#fun_decl fun_decl
      | EClass (i, cl_decl) ->
          Option.iter ~f:m#ident i;
          m#class_decl cl_decl
      | EArrow (fun_decl, _, _) -> m#fun_decl fun_decl
      | EArr l ->
          List.iter l ~f:(function
            | ElementHole -> ()
            | Element e -> m#expression e
            | ElementSpread e -> m#expression e)
      | EObj l ->
          List.iter l ~f:(fun p ->
              match p with
              | Property (i, e) ->
                  m#property_name i;
                  m#expression e
              | PropertyMethod (n, x) ->
                  m#property_name n;
                  m#method_ x
              | PropertySpread e -> m#expression e
              | CoverInitializedName (e, _, _) -> m#early_error e)
      | EStr _ | EBool _ | ENum _ | ERegexp _ -> ()
      | ETemplate l -> m#template l
      | EYield { delegate = _; expr } -> m#expression_o expr
      | EPrivName (Utf8 _) -> ()
      | CoverParenthesizedExpressionAndArrowParameterList e -> m#early_error e
      | CoverCallExpressionAndAsyncArrowHead e -> m#early_error e

    method private method_ x =
      match x with
      | MethodSet fun_decl -> m#fun_decl fun_decl
      | MethodGet fun_decl -> m#fun_decl fun_decl
      | Method fun_decl -> m#fun_decl fun_decl

    method private param p = m#binding_element p

    method private binding_element (b, e) =
      m#binding b;
      m#initialiser_o e

    method private binding x =
      match x with
      | BindingIdent x -> m#ident x
      | BindingPattern x -> m#binding_pattern x

    method private binding_pattern x =
      match x with
      | ObjectBinding { list; rest } ->
          List.iter list ~f:m#binding_property;
          Option.iter rest ~f:m#ident
      | ArrayBinding { list; rest } ->
          List.iter list ~f:m#binding_array_elt;
          Option.iter rest ~f:m#binding

    method private binding_array_elt x = Option.iter x ~f:(fun e -> m#binding_element e)

    method private binding_property x =
      match x with
      | Prop_binding (pn, e) ->
          m#property_name pn;
          m#binding_element e
      | Prop_ident (Prop_and_ident i, e) ->
          m#ident i;
          m#initialiser_o e

    method expression_o x =
      match x with
      | None -> ()
      | Some s -> m#expression s

    method initialiser (e, _) = m#expression e

    method initialiser_o x =
      match x with
      | None -> ()
      | Some i -> m#initialiser i

    method program x = m#statements x

    method function_body x = m#statements x
  end

let expression_equal (a : expression) b =
  match a, b with
  | ENum a, ENum b -> Javascript.Num.equal a b
  | EStr (Utf8 a), EStr (Utf8 b) -> String.equal a b
  | a, b -> Poly.equal a b

(* this optimisation should be done at the lowest common scope *)

module ExprTbl = Hashtbl.Make (struct
  type t = expression

  let hash = function
    | ENum n -> Javascript.Num.hash n
    | EStr (Utf8 s) -> String.hash s
    | e -> Hashtbl.hash e

  let equal = expression_equal
end)

let share_constant js =
  let count = ExprTbl.create 17 in
  let o =
    object (m)
      inherit iter as super

      method expression e =
        match e with
        (* JavaScript engines recognize the pattern
         'typeof x==="number"'; if the string is shared,
         less efficient code is generated. *)
        | EBin (_, EUn (Typeof, e1), EStr _) -> super#expression e1
        | EBin (_, EStr _, EUn (Typeof, e2)) -> super#expression e2
        (* Some js bundler get confused when the argument
         of 'require' is not a literal *)
        | ECall
            ( EVar (S { var = None; name = Utf8 "require"; _ })
            , (ANormal | ANullish)
            , [ Arg (EStr _) ]
            , _ ) -> ()
        | EStr _ | ENum _ -> (
            match ExprTbl.find count e with
            | n -> ExprTbl.replace count e (n + 1)
            | exception Not_found -> ExprTbl.add count e 1)
        | _ -> super#expression e

      (* do not replace constant in switch case *)
      method switch_case e =
        match e with
        | ENum _ | EStr _ -> ()
        | _ -> m#expression e

      method statements l =
        match l with
        | [] -> ()
        | (Expression_statement (EStr _), _) :: rest ->
            List.iter rest ~f:(fun (x, _) -> m#statement x)
        | rest -> List.iter rest ~f:(fun (x, _) -> m#statement x)
    end
  in
  o#program js;
  let all = ExprTbl.create 17 in
  ExprTbl.iter
    (fun x n ->
      let shareit =
        match x with
        | EStr (Utf8 s) when n > 1 ->
            if String.length s < 20
            then Some ("str_" ^ s)
            else Some ("str_" ^ String.sub s ~pos:0 ~len:16 ^ "_abr")
        | ENum s when n > 1 ->
            let s = Javascript.Num.to_string s in
            let l = String.length s in
            if l > 2 then Some ("num_" ^ s) else None
        | _ -> None
      in
      match shareit with
      | Some name ->
          let v = Code.Var.fresh_n name in
          ExprTbl.add all x (V v)
      | _ -> ())
    count;
  if ExprTbl.length all = 0
  then js
  else
    let o =
      object (m)
        inherit map as super

        method expression e =
          match e with
          (* JavaScript engines recognize the pattern
                   'typeof x==="number"'; if the string is shared,
                   less efficient code is generated. *)
          | EBin (op, EUn (Typeof, e1), (EStr _ as e2)) ->
              EBin (op, EUn (Typeof, super#expression e1), e2)
          | EBin (op, (EStr _ as e1), EUn (Typeof, e2)) ->
              EBin (op, e1, EUn (Typeof, super#expression e2))
          (* Some js bundler get confused when the argument
                   of 'require' is not a literal *)
          | ECall
              ( EVar (S { var = None; name = Utf8 "require"; _ })
              , (ANormal | ANullish)
              , [ Arg (EStr _) ]
              , _ ) -> e
          | (EStr _ | ENum _) as x -> (
              match ExprTbl.find_opt all x with
              | None -> super#expression x
              | Some v -> EVar v)
          | _ -> super#expression e

        (* do not replace constant in switch case *)
        method switch_case e =
          match e with
          | ENum _ | EStr _ -> e
          | _ -> m#expression e

        method statements l =
          match l with
          | [] -> []
          | ((Expression_statement (EStr _), _) as prolog) :: rest ->
              prolog :: List.map rest ~f:(fun (x, loc) -> m#statement x, loc)
          | rest -> List.map rest ~f:(fun (x, loc) -> m#statement x, loc)
      end
    in
    let js = o#program js in
    let all = ExprTbl.fold (fun e v acc -> DeclIdent (v, Some (e, N)) :: acc) all [] in
    (Variable_statement (Var, all), N) :: js

type t =
  { use : IdentSet.t
  ; def_var : IdentSet.t
  ; def_local : IdentSet.t
  }

let empty = { use = IdentSet.empty; def_var = IdentSet.empty; def_local = IdentSet.empty }

(* def/used/free variable *)

type block =
  | Catch of formal_parameter
  | Params of formal_parameter_list
  | Var_scope
    (* A scope that anchors [var] declarations but has no parameters: the
         program top level and class static initialization blocks. Like
         [Params], its [var]s do not propagate to an enclosing scope, so it
         must always be recorded. *)
  | Let_scope
(* A lexical block: it anchors block-scoped ([let]/[const]/[using])
         bindings. Its [var]s hoist to the nearest [Params]/[Var_scope]
         ancestor and its uses propagate up via [merge_block_info], so it only
         constrains naming when it binds something block-scoped. *)

class type freevar = object ('a)
  inherit iterator

  method merge_info : 'a -> unit

  method merge_block_info : 'a -> unit

  method record_block : block -> unit

  method state : t

  method def_var : Javascript.ident -> unit

  method def_local : Javascript.ident -> unit

  method use_var : Javascript.ident -> unit

  method get_free : IdentSet.t

  method get_def : IdentSet.t

  method get_use : IdentSet.t
end

class free =
  object (m : 'test)
    inherit iter as super

    val level : int = 0

    val mutable state_ : t = empty

    method state = state_

    method get_free =
      IdentSet.diff m#state.use (IdentSet.union m#state.def_var m#state.def_local)

    method get_def = IdentSet.union m#state.def_var m#state.def_local

    method get_use = m#state.use

    method merge_info from =
      let free = from#get_free in
      state_ <- { state_ with use = IdentSet.union state_.use free }

    method merge_block_info from =
      let use =
        let state = from#state in
        IdentSet.diff state.use state.def_local
      in
      let def_var = from#state.def_var in
      state_ <-
        { use = IdentSet.union state_.use use
        ; def_var = IdentSet.union state_.def_var def_var
        ; def_local = state_.def_local
        }

    method use_var x = state_ <- { state_ with use = IdentSet.add x state_.use }

    method def_var x = state_ <- { state_ with def_var = IdentSet.add x state_.def_var }

    method def_local x =
      state_ <- { state_ with def_local = IdentSet.add x state_.def_local }

    method fun_decl (_k, params, body, _nid) =
      let tbody = ({<state_ = empty; level = succ level>} :> 'test) in
      let ids = bound_idents_of_params params in
      List.iter ids ~f:tbody#def_var;
      tbody#function_body body;
      tbody#formal_parameter_list params;
      tbody#record_block (Params params);
      m#merge_info tbody

    method expression x =
      match x with
      | EVar v -> m#use_var v
      | EFun (ident, (_k, params, body, _nid)) ->
          let tbody = ({<state_ = empty; level = succ level>} :> 'test) in
          let ids = bound_idents_of_params params in
          List.iter ids ~f:tbody#def_var;
          tbody#function_body body;
          tbody#formal_parameter_list params;
          (* The name of a function expression is only bound within
             the function *)
          Option.iter ident ~f:tbody#def_var;
          tbody#record_block (Params params);
          m#merge_info tbody
      | EClass (ident_o, cl_decl) ->
          let same_level = level in
          let cbody = {<state_ = empty; level = same_level>} in
          Option.iter ident_o ~f:cbody#def_var;
          cbody#class_decl cl_decl;
          cbody#record_block Let_scope;
          m#merge_block_info cbody
      | EAssignTarget (ArrayTarget l) ->
          List.iter l ~f:(function
            | TargetElementHole -> ()
            | TargetElementId (i, _) -> m#use_var i
            | TargetElement _ -> ()
            | TargetElementSpread _ -> ());
          super#expression x
      | EAssignTarget (ObjectTarget l) ->
          List.iter l ~f:(function
            | TargetPropertyId (Prop_and_ident i, _) -> m#use_var i
            | TargetProperty _ -> ()
            | TargetPropertyMethod _ -> ()
            | TargetPropertySpread _ -> ());
          super#expression x
      | _ -> super#expression x

    method record_block _ = ()

    method variable_declaration k x =
      let ids = bound_idents_of_variable_declaration x in
      (match k with
      | Let | Const | Using | AwaitUsing -> List.iter ids ~f:m#def_local
      | Var -> List.iter ids ~f:m#def_var);
      super#variable_declaration k x

    method block b =
      let same_level = level in
      let tbody = {<state_ = empty; level = same_level>} in
      tbody#statements b;
      tbody#record_block Let_scope;
      m#merge_block_info tbody

    method class_element x =
      match x with
      | CEStaticBLock l ->
          let tbody = {<state_ = empty; level = level + 1>} in
          tbody#statements l;
          (* A static block anchors its own [var]s (merged with [merge_info],
             so they do not propagate up): it must always be recorded. *)
          tbody#record_block Var_scope;
          m#merge_info tbody
      | _ -> super#class_element x

    method statement x =
      match x with
      | Function_declaration (id, (_k, params, body, _nid)) ->
          let tbody = {<state_ = empty; level = succ level>} in
          let ids = bound_idents_of_params params in
          List.iter ids ~f:tbody#def_var;
          tbody#function_body body;
          tbody#formal_parameter_list params;
          tbody#record_block (Params params);
          m#def_local id;
          m#merge_info tbody
      | Class_declaration (id, cl_decl) ->
          let same_level = level in
          let cbody = {<state_ = empty; level = same_level>} in
          cbody#class_decl cl_decl;
          cbody#record_block Let_scope;
          m#merge_block_info cbody;
          m#def_local id
      | For_statement (Right (((Const | Let) as k), l), e1, e2, (st, _loc)) ->
          let same_level = level in
          let m' = {<state_ = empty; level = same_level>} in
          List.iter ~f:(m'#variable_declaration k) l;
          Option.iter ~f:m'#expression e1;
          Option.iter ~f:m'#expression e2;
          m'#statement st;
          m'#record_block Let_scope;
          m#merge_block_info m'
      | ForIn_statement (Right (((Const | Let) as k), l), e2, (st, _loc))
      | ForOf_statement (Right (((Const | Let) as k), l), e2, (st, _loc))
      | ForAwaitOf_statement (Right (((Const | Let) as k), l), e2, (st, _loc)) ->
          let same_level = level in
          let m' = {<state_ = empty; level = same_level>} in
          m'#for_binding k l;
          m'#expression e2;
          m'#statement st;
          m'#record_block Let_scope;
          m#merge_block_info m'
      | Switch_statement (e, l, def, l') ->
          let same_level = level in
          let m' = {<state_ = empty; level = same_level>} in
          let clause (e, s) =
            m'#switch_case e;
            m'#statements s
          in
          List.iter l ~f:clause;
          List.iter l' ~f:clause;
          Option.iter def ~f:(fun l -> m'#statements l);
          m#expression e;
          m'#record_block Let_scope;
          m#merge_block_info m'
      | Try_statement (b, w, f) ->
          let same_level = level in
          m#block b;
          (match w with
          | None -> ()
          | Some (None, b) -> m#block b
          | Some (Some id, block) ->
              let tw = {<state_ = empty; level = same_level>} in
              tw#statements block;
              (* Visit the catch parameter so that uses occurring in
                 destructuring default expressions and computed
                 property keys are recorded; the idents it binds are
                 removed from [use] below. *)
              tw#formal_parameter_list { list = [ id ]; rest = None };
              tw#record_block (Catch id);
              (* special merge here *)
              (* we need to propagate both def and use .. *)
              (* .. except the use of 'id' since its scope is limited
                 to 'block' *)
              let ids = bound_idents_of_binding (fst id) in
              let clean set =
                List.fold_left ids ~init:set ~f:(fun set id -> IdentSet.remove id set)
              in
              let def_var = tw#state.def_var in
              let use = clean (IdentSet.diff tw#state.use tw#state.def_local) in
              state_ <-
                { use = IdentSet.union state_.use use
                ; def_var = IdentSet.union state_.def_var def_var
                ; def_local = state_.def_local
                });
          Option.iter f ~f:(fun f -> m#block f)
      | Import ({ from = _; kind; withClause = _ }, _) ->
          (match kind with
          | Source i | DeferNamespace i -> m#def_local i
          | Namespace (iopt, i) ->
              Option.iter ~f:m#def_local iopt;
              m#def_local i
          | Named (iopt, l) ->
              Option.iter ~f:m#def_local iopt;
              List.iter ~f:(fun (_, id) -> m#def_local id) l
          | Default import_default -> m#def_local import_default
          | SideEffect -> ());
          super#statement x
      | _ -> super#statement x

    method for_binding k x =
      (match x with
      | BindingIdent x -> (
          match k with
          | Let | Const | Using | AwaitUsing -> m#def_local x
          | Var -> m#def_var x)
      | BindingPattern x -> (
          let ids = bound_idents_of_pattern x in
          match k with
          | Let | Const | Using | AwaitUsing -> List.iter ids ~f:m#def_local
          | Var -> List.iter ids ~f:m#def_var));
      super#for_binding k x
  end

type scope =
  | Module
  | Script
  | Lexical_block
  | Fun_block of ident option

let declared scope params body =
  let declared_names = ref StringSet.empty in
  let decl_var x =
    match x with
    | S { name = Utf8 name; _ } -> declared_names := StringSet.add name !declared_names
    | _ -> ()
  in
  (match scope with
  | Module -> ()
  | Script -> ()
  | Lexical_block -> ()
  | Fun_block None -> ()
  | Fun_block (Some x) -> decl_var x);
  List.iter params ~f:(fun x -> decl_var x);
  (* Scopes that hoist [var] declarations ([Fun_block]/[Module]) must be
     scanned recursively to collect vars nested at any depth. Lexical scopes
     ([Lexical_block]/[Script]) only ever declare names at their own top level
     (they never hoist [var], and block-scoped declarations below the top level
     belong to the inner scope), so descending into nested block/loop/switch
     scopes would be wasted work that re-scans the same statements once per
     enclosing scope (quadratic in nesting depth). *)
  let descend_into_nested_scopes =
    match scope with
    | Fun_block _ | Module -> true
    | Lexical_block | Script -> false
  in
  (object (self)
     (* [nested] becomes [true] once we descend into an inner block/loop/switch
        scope (only done when [descend_into_nested_scopes]). Below the top level
        we collect only hoisted [var]s; block-scoped [let]/[const] and
        function/class declarations belong to the inner scope. *)
     val nested = false

     inherit iter as super

     method expression _ = ()

     method fun_decl _ = ()

     method class_decl _ = ()

     method statement x =
       match scope, x with
       | (Lexical_block | Fun_block _ | Module), Function_declaration (id, fd) ->
           if not nested then decl_var id;
           self#fun_decl fd
       | Script, Function_declaration (_, fd) ->
           (* ECMAScript 8.2.10: At the top level of a function or
                script, inner function declarations are treated like
                var declarations *)
           self#fun_decl fd
       | (Lexical_block | Fun_block _ | Module | Script), Class_declaration (id, cl_decl)
         ->
           if not nested then decl_var id;
           self#class_decl cl_decl
       | _, For_statement (Right ((Const | Let), _), _, _, (st, _))
       | _, ForOf_statement (Right ((Const | Let), _), _, (st, _))
       | _, ForAwaitOf_statement (Right ((Const | Let), _), _, (st, _))
       | _, ForIn_statement (Right ((Const | Let), _), _, (st, _)) ->
           (* A [let]/[const] for-binding is block-scoped: it belongs to the
              loop, not the enclosing scope. Since we reach here with
              [nested = true], the binding would not be collected anyway, so we
              only need to look for hoisted vars in the body. *)
           if descend_into_nested_scopes
           then
             let m = {<nested = true>} in
             m#statement st
       | _, Switch_statement (_, l, def, l') ->
           if descend_into_nested_scopes
           then (
             let m = {<nested = true>} in
             List.iter l ~f:(fun (_, s) -> m#statements s);
             Option.iter def ~f:(fun l -> m#statements l);
             List.iter l' ~f:(fun (_, s) -> m#statements s))
       | _, Import ({ kind; from = _; withClause = _ }, _loc) -> (
           match kind with
           | Source i | DeferNamespace i -> decl_var i
           | Namespace (iopt, i) ->
               Option.iter ~f:decl_var iopt;
               decl_var i
           | Named (iopt, l) ->
               Option.iter ~f:decl_var iopt;
               List.iter ~f:(fun (_, id) -> decl_var id) l
           | Default import_default -> decl_var import_default
           | SideEffect -> ())
       | (Fun_block _ | Lexical_block | Module | Script), _ -> super#statement x

     method export e =
       match e with
       | ExportVar (_k, _l) -> ()
       | ExportFun (_id, _f) -> ()
       | ExportClass (_id, _f) -> ()
       | ExportNames l -> List.iter ~f:(fun (id, _) -> self#ident id) l
       | ExportDefaultFun (Some id, decl) ->
           if not nested then decl_var id;
           self#fun_decl decl
       | ExportDefaultClass (Some id, decl) ->
           if not nested then decl_var id;
           self#class_decl decl
       | ExportDefaultFun (None, decl) -> self#fun_decl decl
       | ExportDefaultClass (None, decl) -> self#class_decl decl
       | ExportDefaultExpression e -> self#expression e
       | ExportFrom { from = _; kind = _; withClause = _ } -> ()
       | CoverExportFrom _ -> ()

     method variable_declaration k l =
       if
         match k with
         | Let | Const | Using | AwaitUsing -> not nested
         | Var -> descend_into_nested_scopes
       then
         let ids = bound_idents_of_variable_declaration l in
         List.iter ids ~f:decl_var

     method block l =
       if descend_into_nested_scopes
       then
         let m = {<nested = true>} in
         m#statements l

     method for_binding k p =
       if
         match k with
         | Let | Const | Using | AwaitUsing -> not nested
         | Var -> descend_into_nested_scopes
       then
         match p with
         | BindingIdent i -> decl_var i
         | BindingPattern p ->
             let ids = bound_idents_of_pattern p in
             List.iter ids ~f:decl_var
  end)
    #statements
    body;
  !declared_names

let declared_names p = declared Module [] p

class fast_freevar f =
  object (m)
    inherit iter as super

    val decl = StringSet.empty

    method private update_state scope params iter_body =
      let declared_names = StringSet.union decl (declared scope params iter_body) in
      {<decl = declared_names>}

    method ident x : unit =
      match x with
      | V _ -> ()
      | S { name = Utf8 name; _ } -> if not (StringSet.mem name decl) then f name

    method class_element x =
      match x with
      | CEStaticBLock l ->
          let m' = m#update_state (Fun_block None) [] l in
          m'#statements l
      | _ -> super#class_element x

    method fun_decl (_k, params, body, _nid) =
      let ids = bound_idents_of_params params in
      let m' = m#update_state (Fun_block None) ids body in
      m'#formal_parameter_list params;
      m'#function_body body

    method program p =
      let m' = m#update_state Module [] p in
      m'#statements p

    method expression e =
      match e with
      | EFun (ident, (_k, params, body, _nid)) ->
          let ids = bound_idents_of_params params in
          let m' = m#update_state (Fun_block ident) ids body in
          Option.iter ident ~f:m'#ident;
          m'#formal_parameter_list params;
          m'#function_body body
      | EClass (Some id, cl_decl) ->
          let m' = m#update_state Lexical_block [ id ] [] in
          m'#ident id;
          m'#class_decl cl_decl
      | _ -> super#expression e

    method statement s =
      match s with
      | Function_declaration (id, (_k, params, body, _nid)) ->
          let ids = bound_idents_of_params params in
          let m' = m#update_state (Fun_block None) ids body in
          m#ident id;
          m'#formal_parameter_list params;
          m'#function_body body
      | For_statement (Right (((Const | Let) as k), l), e1, e2, (st, _loc)) ->
          let ids = List.concat_map ~f:bound_idents_of_variable_declaration l in
          let m' = m#update_state Lexical_block ids [] in
          List.iter ~f:(m'#variable_declaration k) l;
          Option.iter ~f:m'#expression e1;
          Option.iter ~f:m'#expression e2;
          m'#statement st
      | ForOf_statement (Right (((Const | Let) as k), l), e2, (st, _loc)) ->
          let ids = bound_idents_of_binding l in
          let m' = m#update_state Lexical_block ids [] in
          m'#for_binding k l;
          m'#expression e2;
          m'#statement st
      | ForAwaitOf_statement (Right (((Const | Let) as k), l), e2, (st, _loc)) ->
          let ids = bound_idents_of_binding l in
          let m' = m#update_state Lexical_block ids [] in
          m'#for_binding k l;
          m'#expression e2;
          m'#statement st
      | ForIn_statement (Right (((Const | Let) as k), l), e2, (st, _loc)) ->
          let ids = bound_idents_of_binding l in
          let m' = m#update_state Lexical_block ids [] in
          m'#for_binding k l;
          m'#expression e2;
          m'#statement st
      | Block l ->
          let m' = m#update_state Lexical_block [] l in
          m'#statements l
      | Try_statement (block, catch, final) ->
          let () =
            let m' = m#update_state Lexical_block [] block in
            m'#statements block
          in
          let () =
            match final with
            | None -> ()
            | Some final ->
                let m' = m#update_state Lexical_block [] final in
                m'#statements final
          in
          let () =
            match catch with
            | None -> ()
            | Some (i, catch) ->
                let i, l =
                  match i with
                  | None -> None, []
                  | Some ((pat, _) as p) ->
                      let ids = bound_idents_of_binding pat in
                      let l =
                        List.filter ids ~f:(function
                          | S { name = Utf8 name; _ } -> not (StringSet.mem name decl)
                          | V _ -> false)
                      in
                      Some p, l
                in
                let m' = m#update_state Lexical_block l catch in
                Option.iter i ~f:(fun i -> m'#formal_parameter_list (list [ i ]));
                m'#statements catch
          in
          ()
      | Switch_statement (e, l, def, l') ->
          let all =
            let r = ref [] in
            Option.iter def ~f:(fun l -> r := List.rev_append l !r);
            List.iter l ~f:(fun (_, s) -> r := List.rev_append s !r);
            List.iter l' ~f:(fun (_, s) -> r := List.rev_append s !r);
            !r
          in
          let m' = m#update_state Lexical_block [] all in
          m#expression e;
          List.iter l ~f:(fun (e, s) ->
              m'#switch_case e;
              m'#statements s);
          Option.iter def ~f:(fun l -> m'#statements l);
          List.iter l' ~f:(fun (e, s) ->
              m'#switch_case e;
              m'#statements s)
      | _ -> super#statement s
  end

class rename_variable ~esm =
  object (m)
    inherit map as super

    val subst = StringMap.empty

    val decl = StringSet.empty

    val labels = StringMap.empty

    method update_state scope params iter_body =
      let declared_names = declared scope params iter_body in
      (* Labels are not visible across function and class static block
         boundaries *)
      let labels =
        match scope with
        | Fun_block _ -> StringMap.empty
        | _ -> labels
      in
      {<subst = StringSet.fold
                  (fun name subst -> StringMap.add name (Code.Var.fresh_n name) subst)
                  declared_names
                  subst
       ; decl = declared_names
       ; labels>}

    method ident x =
      match x with
      | V _ -> x
      | S { name = Utf8 name; _ } -> (
          match StringMap.find_opt name subst with
          | Some v -> V v
          | None -> x)

    method class_element x =
      match x with
      | CEStaticBLock l ->
          let m' = m#update_state (Fun_block None) [] l in
          CEStaticBLock (m'#statements l)
      | _ -> super#class_element x

    method fun_decl (k, params, body, nid) =
      let ids = bound_idents_of_params params in
      let m' = m#update_state (Fun_block None) ids body in
      k, m'#formal_parameter_list params, m'#function_body body, m#loc nid

    method program p =
      if esm
      then
        let m' = m#update_state Module [] p in
        m'#statements p
      else
        let m' = m#update_state Script [] p in
        m'#statements p

    method binding_property x =
      match x with
      | Prop_ident (Prop_and_ident (S { name = Utf8 name' as name; _ } as ident), e)
        when StringMap.mem name' subst ->
          let x = Prop_binding (PNI name, (BindingIdent ident, e)) in
          super#binding_property x
      | x -> super#binding_property x

    method expression e =
      match e with
      | EFun (ident, (k, params, body, nid)) ->
          let ids = bound_idents_of_params params in
          let m' = m#update_state (Fun_block ident) ids body in
          EFun
            ( Option.map ident ~f:m'#ident
            , (k, m'#formal_parameter_list params, m'#function_body body, m#loc nid) )
      | EClass (Some id, cl_decl) ->
          let m' = m#update_state Lexical_block [ id ] [] in
          EClass (Some (m'#ident id), m'#class_decl cl_decl)
      | EAssignTarget (ObjectTarget l) ->
          let l =
            List.map l ~f:(function
              | TargetPropertyId
                  (Prop_and_ident (S { name = Utf8 name' as name; _ } as ident), rhs)
                when StringMap.mem name' subst ->
                  TargetProperty (PNI name, EVar ident, rhs)
              | b -> b)
          in
          super#expression (EAssignTarget (ObjectTarget l))
      | _ -> super#expression e

    method statement s =
      match s with
      | Labelled_statement (l, (s, loc)) ->
          let l, m =
            match l with
            | L _ -> l, m
            | S (Utf8 u) ->
                let l = Label.fresh () in
                let m = {<labels = StringMap.add u l labels>} in
                l, m
          in
          Labelled_statement (l, (m#statement s, loc))
      | Break_statement (Some l) -> (
          match l with
          | L _ -> s
          | S (Utf8 l) -> (
              match StringMap.find_opt l labels with
              | None -> s
              | Some l -> Break_statement (Some l)))
      | Continue_statement (Some l) -> (
          match l with
          | L _ -> s
          | S (Utf8 l) -> (
              match StringMap.find_opt l labels with
              | None -> s
              | Some l -> Continue_statement (Some l)))
      | Function_declaration (id, (k, params, body, nid)) ->
          let ids = bound_idents_of_params params in
          let m' = m#update_state (Fun_block None) ids body in
          Function_declaration
            ( m#ident id
            , (k, m'#formal_parameter_list params, m'#function_body body, m#loc nid) )
      | For_statement (Right (((Const | Let) as k), l), e1, e2, (st, loc)) ->
          let ids = List.concat_map ~f:bound_idents_of_variable_declaration l in
          let m' = m#update_state Lexical_block ids [] in
          For_statement
            ( Right (k, List.map ~f:(m'#variable_declaration k) l)
            , Option.map ~f:m'#expression e1
            , Option.map ~f:m'#expression e2
            , (m'#statement st, m'#loc loc) )
      | ForOf_statement (Right (((Const | Let) as k), l), e2, (st, loc)) ->
          let ids = bound_idents_of_binding l in
          let m' = m#update_state Lexical_block ids [] in
          ForOf_statement
            ( Right (k, m'#for_binding k l)
            , m'#expression e2
            , (m'#statement st, m'#loc loc) )
      | ForAwaitOf_statement (Right (((Const | Let) as k), l), e2, (st, loc)) ->
          let ids = bound_idents_of_binding l in
          let m' = m#update_state Lexical_block ids [] in
          ForAwaitOf_statement
            ( Right (k, m'#for_binding k l)
            , m'#expression e2
            , (m'#statement st, m'#loc loc) )
      | ForIn_statement (Right (((Const | Let) as k), l), e2, (st, loc)) ->
          let ids = bound_idents_of_binding l in
          let m' = m#update_state Lexical_block ids [] in
          ForIn_statement
            ( Right (k, m'#for_binding k l)
            , m'#expression e2
            , (m'#statement st, m'#loc loc) )
      | Block l ->
          let m' = m#update_state Lexical_block [] l in
          Block (m'#statements l)
      | Try_statement (block, catch, final) ->
          let block =
            let m' = m#update_state Lexical_block [] block in
            m'#statements block
          in
          let final =
            match final with
            | None -> None
            | Some final ->
                let m' = m#update_state Lexical_block [] final in
                Some (m'#statements final)
          in
          let catch =
            match catch with
            | None -> None
            | Some (i, catch) ->
                let i, l =
                  match i with
                  | None -> None, []
                  | Some ((pat, _) as p) ->
                      let ids = bound_idents_of_binding pat in
                      let l =
                        List.filter ids ~f:(function
                          | S { name = Utf8 name; _ } -> not (StringSet.mem name decl)
                          | V _ -> false)
                      in
                      Some p, l
                in
                let m' = m#update_state Lexical_block l catch in
                let i =
                  match i with
                  | None -> None
                  | Some i -> (
                      match m'#formal_parameter_list (list [ i ]) with
                      | { list = [ i ]; rest = None } -> Some i
                      | _ -> assert false)
                in
                Some (i, m'#statements catch)
          in
          Try_statement (block, catch, final)
      | Switch_statement (e, l, def, l') ->
          let all =
            let r = ref [] in
            Option.iter def ~f:(fun l -> r := List.rev_append l !r);
            List.iter l ~f:(fun (_, s) -> r := List.rev_append s !r);
            List.iter l' ~f:(fun (_, s) -> r := List.rev_append s !r);
            !r
          in
          let m' = m#update_state Lexical_block [] all in
          Switch_statement
            ( m#expression e
            , List.map l ~f:(fun (e, s) -> m'#switch_case e, m'#statements s)
            , (match def with
              | None -> None
              | Some l -> Some (m'#statements l))
            , List.map l' ~f:(fun (e, s) -> m'#switch_case e, m'#statements s) )
      | _ -> super#statement s
  end

class compact_vardecl =
  let expr_eq id e = EBin (Eq, EVar id, e) in
  object (m)
    inherit map as super

    val mutable insert_ = IdentSet.empty

    method private var x = insert_ <- IdentSet.add x insert_

    method fun_decl (k, params, body, nid) =
      let m' = {<insert_ = IdentSet.empty>} in
      let params = m'#formal_parameter_list params in
      let body = m'#function_body body in
      let body = m'#pack body in
      k, params, body, m#loc nid

    method private split x =
      let rec loop = function
        | ESeq (e1, e2) -> loop e1 @ loop e2
        | e -> [ e ]
      in
      loop x

    method pack rest =
      let all = insert_ in
      let may_flush rem vars s instr =
        if List.is_empty vars
        then rem, [], s :: instr
        else rem, [], s :: (Variable_statement (Var, List.rev vars), N) :: instr
      in
      let rem, vars, instr =
        List.fold_left rest ~init:(all, [], []) ~f:(fun (rem, vars, instr) (s, loc) ->
            match s with
            | Expression_statement e ->
                let l = m#split e in
                List.fold_left l ~init:(rem, vars, instr) ~f:(fun (rem, vars, instr) e ->
                    match e with
                    | EBin (Eq, EVar id, exp) when IdentSet.mem id rem ->
                        ( IdentSet.remove id rem
                        , DeclIdent (id, Some (exp, N)) :: vars
                        , instr )
                    | x -> may_flush rem vars (Expression_statement x, N) instr)
            | Function_declaration _ as x -> rem, vars, (x, loc) :: instr
            | _ as s -> may_flush rem vars (s, loc) instr)
      in
      let instr =
        match vars with
        | [] -> List.rev instr
        | d ->
            let d = Variable_statement (Var, List.rev d) in
            List.rev ((d, N) :: instr)
      in
      let l = IdentSet.fold (fun x acc -> DeclIdent (x, None) :: acc) rem [] in
      match l, instr with
      | [], _ -> instr
      | l, (Variable_statement (Var, l'), loc) :: rest ->
          (Variable_statement (Var, List.rev_append l l'), loc) :: rest
      | l, _ -> (Variable_statement (Var, l), N) :: instr

    method statements s =
      let s = super#statements s in
      List.concat_map s ~f:(fun (s, loc) ->
          match s with
          | Variable_statement (Var, l) ->
              List.filter_map l ~f:(function
                | DeclIdent (x, Some (init, loc)) ->
                    m#var x;
                    Some (Expression_statement (expr_eq x init), loc)
                | DeclIdent (x, None) ->
                    m#var x;
                    None
                | DeclPattern _ as x -> Some (Variable_statement (Var, [ x ]), loc))
          | s -> [ s, loc ])

    method program p =
      let p = super#program p in
      let body = m#pack p in
      body
  end

(* Statements scoped to their enclosing block, which cannot be the body of
   an [if] or a loop *)
let is_declaration (s, _) =
  match s with
  | Variable_statement ((Let | Const | Using | AwaitUsing), _)
  | Function_declaration _ | Class_declaration _ -> true
  | _ -> false

(* - Group variable_statement together *)
(* - Remove unnecessary block *)
class clean =
  object (_m)
    inherit map as super

    method statements l =
      let l = super#statements l in
      (* Whether the code below would leave the list unchanged: we
         then return it as is, to avoid allocating a copy *)
      let rec unchanged l =
        match l with
        | [] -> true
        | ((Empty_statement | Expression_statement (EVar _)), _) :: _ -> false
        | (Variable_statement _, U) :: _ -> false
        | (Variable_statement (k1, _), _) :: ((Variable_statement (k2, _), _) :: _ as r)
          -> (
            match k1, k2 with
            | Let, Let | Var, Var | Const, Const | Using, Using | AwaitUsing, AwaitUsing
              -> false
            | (Let | Var | Const | Using | AwaitUsing), _ -> unchanged r)
        | _ :: r -> unchanged r
      in
      if unchanged l
      then l
      else
        List.filter l ~f:(function
          | (Empty_statement | Expression_statement (EVar _)), _ -> false
          | _ -> true)
        |> List.group ~f:(fun (x, _) (prev, _) ->
            match prev, x with
            | Variable_statement (k1, _), Variable_statement (k2, _) -> (
                match k1, k2 with
                | Let, Let -> true
                | Var, Var -> true
                | Const, Const -> true
                | Using, Using -> true
                | AwaitUsing, AwaitUsing -> true
                | (Let | Var | Const | Using | AwaitUsing), _ -> false)
            | _, _ -> false)
        |> List.map ~f:(function
          | (Variable_statement (k1, _), _) :: _ as l ->
              let loc =
                List.find_map l ~f:(fun (_, loc) ->
                    match loc with
                    | N | U -> None
                    | Pi _ -> Some loc)
                |> function
                | None -> N
                | Some x -> x
              in

              ( Variable_statement
                  ( k1
                  , List.concat_map l ~f:(function
                      | Variable_statement (_, l), _ -> l
                      | _ -> assert false) )
              , loc )
          | [ x ] -> x
          | [] | _ :: _ :: _ -> assert false)

    method statement s =
      let s = super#statement s in
      let b = function
        | Block [], loc -> Empty_statement, loc
        | Block [ x ], _ when not (is_declaration x) -> x
        | b -> b
      in
      let bopt = function
        | Some (Block [], _) -> None
        | Some (Block [ x ], _) when not (is_declaration x) -> Some x
        | Some (Empty_statement, _) -> None
        | Some _ as b -> b
        | None -> None
      in
      match s with
      | If_statement (if', then', else') -> (
          match b then', bopt else' with
          (* Branches can become empty once the assignments [x = x] are removed *)
          | (Empty_statement, _), None -> Expression_statement if'
          | (Empty_statement, _), Some else' ->
              If_statement (Js_simpl.enot if', else', None)
          | then'', else'' ->
              if phys_equal then'' then' && phys_equal else'' else'
              then s
              else If_statement (if', then'', else''))
      | Do_while_statement (do', while') ->
          let do'' = b do' in
          if phys_equal do'' do' then s else Do_while_statement (do'', while')
      | While_statement (cond, st) ->
          let st' = b st in
          if phys_equal st' st then s else While_statement (cond, st')
      | For_statement (p1, p2, p3, st) ->
          let st' = b st in
          if phys_equal st' st then s else For_statement (p1, p2, p3, st')
      | ForIn_statement (param, e, st) ->
          let st' = b st in
          if phys_equal st' st then s else ForIn_statement (param, e, st')
      | ForOf_statement (param, e, st) ->
          let st' = b st in
          if phys_equal st' st then s else ForOf_statement (param, e, st')
      | ForAwaitOf_statement (param, e, st) ->
          let st' = b st in
          if phys_equal st' st then s else ForAwaitOf_statement (param, e, st')
      | Switch_statement (e, l, Some [], []) -> Switch_statement (e, l, None, [])
      | s -> s
  end

let use_fun_context l =
  let exception True in
  try
    (object
       inherit iter as super

       method fun_decl _ = ()

       method ident x =
         match x with
         (* An ArrowFunction does not define local bindings for
            arguments, super, this, or new.target. *)
         | S { name = Utf8 ("this" | "arguments" | "super" | "new" (* new.target *)); _ }
           -> raise True
         | _ -> ()

       method expression x =
         match x with
         | EArrow (_, _, ANo_fun_context) -> ()
         | EArrow (_, _, AUse_parent_fun_context) -> raise True
         | EArrow (fun_decl, _, AUnknown) -> super#fun_decl fun_decl
         | _ -> super#expression x
    end)
      #statements
      l;
    false
  with True -> true

(* [var]-bound idents of a statement, ignoring nested functions and
   classes (whose [var]s are scoped to their own body). *)
let hoisted_vars st =
  let vars = ref [] in
  (object
     inherit iter as super

     (* [var] declarations cannot occur inside expressions, except
        within function and class bodies, which have their own scope. *)
     method expression _ = ()

     method statement s =
       match s with
       | Function_declaration _ | Class_declaration _ -> ()
       | _ -> super#statement s

     method variable_declaration k d =
       match k with
       | Var -> vars := List.rev_append (bound_idents_of_variable_declaration d) !vars
       | Let | Const | Using | AwaitUsing -> ()

     method for_binding k b =
       match k with
       | Var -> vars := List.rev_append (bound_idents_of_binding b) !vars
       | Let | Const | Using | AwaitUsing -> ()
  end)
    #statement
    st;
  List.rev !vars

(* All idents mentioned in a list of statements, skipping the dead
   branches of constant conditionals (which [simpl] folds away, see
   below). Nested functions are included: they can reference [var]s of
   an enclosing scope. *)
let live_idents_of_statements body =
  let ids = ref IdentSet.empty in
  (object (m)
     inherit iter as super

     method ident i = ids := IdentSet.add i !ids

     method statement s =
       match s with
       | If_statement (ENum n, (iftrue, _), _) when Num.is_one n -> m#statement iftrue
       | If_statement (ENum n, _, Some (iffalse, _)) when Num.is_zero n ->
           m#statement iffalse
       | If_statement (ENum n, _, None) when Num.is_zero n -> ()
       | _ -> super#statement s
  end)
    #statements
    body;
  !ids

(* - Split variable_statement *)
(* - rewrite assign_op *)
(* - rewrite function_expression into function_declaration *)
(* - if simplification *)
(* - arithmetic simplification *)
(* - remove unnecessary var keywords *)
class simpl =
  object (m)
    inherit map as super

    val declared = Code.Var.Tbl.make () false

    method private declare ident =
      match ident with
      | V var -> Code.Var.Tbl.set declared var true
      | S _ -> ()

    method private declare_list idents = List.iter ~f:(fun id -> m#declare id) idents

    method! fun_decl f =
      let _, params, _, _ = f in
      m#declare_list (bound_idents_of_params params);
      super#fun_decl f

    method variable_declaration kind x =
      (match kind, x with
      | Var, DeclIdent (id, _) -> m#declare id
      | Var, DeclPattern (p, _) -> m#declare_list (bound_idents_of_pattern p)
      | (Let | Const | Using | AwaitUsing), _ -> ());
      super#variable_declaration kind x

    method expression e =
      let e = super#expression e in
      let is_zero x =
        match Num.to_string x with
        | "0" | "0." -> true
        | _ -> false
      in
      let assign_op op =
        match op with
        | Mul -> StarEq
        | Div -> SlashEq
        | Mod -> ModEq
        | Plus -> PlusEq
        | Minus -> MinusEq
        | Lsl -> LslEq
        | Asr -> AsrEq
        | Lsr -> LsrEq
        | Band -> BandEq
        | Bxor -> BxorEq
        | Bor -> BorEq
        | Exp -> ExpEq
        | _ -> assert false
      in
      let has_assign_op op =
        match op with
        | Mul | Div | Mod | Plus | Minus | Lsl | Asr | Lsr | Band | Bxor | Bor | Exp ->
            true
        (* The logical assignments [||=], [&&=] and [??=] are not used: they
           are ES2021, while the generated code targets ES2020 *)
        | _ -> false
      in
      let is_commutative_op op =
        match op with
        (* [Plus] is excluded: JavaScript [+] doubles as string
           concatenation, which is not commutative. Rewriting [x = e + x]
           into [x += e] would silently reverse the operands when [e]
           and [x] are strings. *)
        | Mul | Band | Bxor | Bor -> true
        | _ -> false
      in
      match e with
      (* b ? e : b --> b && e *)
      | ECond (EVar x, e1, EVar y) when ident_equal x y -> EBin (And, EVar x, e1)
      (* b ? b : e --> b || e *)
      | ECond (EVar x, EVar y, e2) when ident_equal x y -> EBin (Or, EVar x, e2)
      (* !c ? a : b --> c ? b : a *)
      | ECond (EUn (Not, c), e1, e2) -> ECond (c, e2, e1)
      | EUn (Not, (EBin ((EqEqEq | NotEqEq | EqEq | NotEq), _, _) as e)) ->
          Js_simpl.enot e
      | EBin (Plus, e1, e2) -> (
          match e1, e2 with
          | _, ENum n when Num.is_neg n -> EBin (Minus, e1, ENum (Num.neg n))
          | ENum n, _ when Num.is_neg n -> EBin (Minus, e2, ENum (Num.neg n))
          | ENum zero, (ENum _ as x) when is_zero zero -> x
          | (ENum _ as x), ENum zero when is_zero zero -> x
          | _ -> e)
      | EBin (Minus, e1, e2) -> (
          match e1, e2 with
          | _, ENum n when Num.is_neg n -> EBin (Plus, e1, ENum (Num.neg n))
          | (ENum _ as x), ENum zero when is_zero zero -> x
          | _ -> e)
      | EFun
          (None, (({ generator = false; async = true | false }, _, body, _) as fun_decl))
        when Config.Flag.es6 () && not (use_fun_context body) ->
          let consise =
            match body with
            | [ (Return_statement _, _) ] -> true
            | _ -> false
          in
          EArrow (fun_decl, consise, ANo_fun_context)
      | EArrow (((_, _, body, _) as fun_decl), consise, AUnknown) ->
          if use_fun_context body
          then EArrow (fun_decl, consise, AUse_parent_fun_context)
          else EArrow (fun_decl, consise, ANo_fun_context)
      | EBin (Eq, EVar x, EBin (op, EVar y, e)) when ident_equal x y && has_assign_op op
        -> EBin (assign_op op, EVar x, e)
      | EBin (Eq, EVar x, EBin (op, e, EVar y))
        when ident_equal x y && has_assign_op op && is_commutative_op op ->
          EBin (assign_op op, EVar x, e)
      | e -> e

    val mutable in_var_sequence = false

    method private with_in_var_sequence seq f v =
      let old = in_var_sequence in
      in_var_sequence <- seq;
      let result = f v in
      in_var_sequence <- old;
      result

    method statement s =
      let s =
        match s with
        | Variable_statement (Var, [ DeclIdent (V x, Some (EVar (V y), _)) ])
          when Code.Var.equal x y && Code.Var.Tbl.get declared x -> Empty_statement
        | Variable_statement (Var, [ DeclIdent (V x, None) ])
          when Code.Var.Tbl.get declared x -> Empty_statement
        | Expression_statement (EBin (Eq, EVar (V x), EVar (V y))) when Code.Var.equal x y
          -> Empty_statement
        | Variable_statement (Var, [ DeclIdent (V x, Some (expr, _)) ])
          when Code.Var.Tbl.get declared x && not in_var_sequence ->
            Expression_statement (EBin (Eq, EVar (V x), expr))
        | _ -> s
      in
      let s = m#with_in_var_sequence false super#statement s in
      match s with
      | Block [ x ] when not (is_declaration x) -> fst x
      | _ -> s

    (* Idents mentioned in the live code of the enclosing [var] scopes,
       innermost first. Computed lazily: it is only needed when a
       constant conditional with [var] declarations in its dead branch
       is folded. *)
    val mutable live_idents : IdentSet.t Lazy.t list = []

    method private with_live_scope body f =
      let saved = live_idents in
      live_idents <- lazy (live_idents_of_statements body) :: saved;
      let result = f () in
      live_idents <- saved;
      result

    method program p = m#with_live_scope p (fun () -> m#statements_top (m#statements p))

    method function_body b =
      m#with_live_scope b (fun () -> m#statements_top (m#statements b))

    method private statements_top l =
      (* In strict mode, functions inside blocks are scoped to that
         block. Prior to ES2015, block-level functions were forbidden
         in strict mode. *)
      List.map l ~f:(function s, loc ->
          (match s with
          | Variable_statement
              ((Var | Let | Const), [ DeclIdent (addr, Some (EFun (None, decl), loc)) ])
            -> Function_declaration (addr, decl), loc
          | Variable_statement ((Var | Let | Const), ([] | _ :: _ :: _)) -> assert false
          | s -> s, loc))

    method statements s =
      (* Process a single statement: var->expr conversion and if simplifications.
         Returns (acc, is_var) where is_var indicates if result is a var statement. *)
      let rec process_one acc prev_is_var st loc =
        (* Drop branches of if-statements with constant conditions before
           visiting, so that variables declared in dropped branches are not
           added to the [declared] set. *)
        let st, loc, dropped =
          match st with
          (* if (1) e1 ... --> e1 *)
          | If_statement (ENum n, (iftrue, iftrue_loc), iffalse) when Num.is_one n ->
              iftrue, iftrue_loc, Option.map ~f:fst iffalse
          (* if (0) e1 else e2 --> e2 *)
          | If_statement (ENum n, (iftrue, _), Some (iffalse, iffalse_loc))
            when Num.is_zero n -> iffalse, iffalse_loc, Some iftrue
          | If_statement (ENum n, (iftrue, _), None) when Num.is_zero n ->
              Empty_statement, loc, Some iftrue
          | _ -> st, loc, None
        in
        let st = m#with_in_var_sequence prev_is_var m#statement st in
        let is_var =
          match st with
          | Variable_statement (Var, _) -> true
          | Empty_statement -> prev_is_var
          | _ -> false
        in
        let acc =
          match st with
          (* if (e1) return e2 else return e3 --> return e1 ? e2 : e3 *)
          | If_statement
              ( cond
              , (Return_statement (Some e1, _), _)
              , Some (Return_statement (Some e2, _), _) ) ->
              ( Return_statement
                  ( Some (ECond (cond, e1, e2))
                  , U
                    (*TODO: it would be better to use the location of the
                      end of the function, but we can't easily get it. *)
                  )
              , loc )
              :: acc
          (* if (e1) v1 = e2 else v1 = e3 --> v1 = e1 ? e2 : e3 *)
          | If_statement
              ( cond
              , (Expression_statement (EBin (Eq, v1, e1)), _)
              , Some (Expression_statement (EBin (Eq, v2, e2)), _) )
            when expression_equal v1 v2 ->
              (Expression_statement (EBin (Eq, v1, ECond (cond, e1, e2))), loc) :: acc
          (* if (e1) return e2; return e3 --> return e1 ? e2 : e3 *)
          | Return_statement (Some e, rloc) ->
              let rec fold acc e rloc loc =
                match acc with
                | (If_statement (cond, (Return_statement (Some e1, _), _), None), if_loc)
                  :: acc -> fold acc (ECond (cond, e1, e)) rloc if_loc
                | _ -> (Return_statement (Some e, rloc), loc) :: acc
              in
              fold acc e rloc loc
          (* The following optimizations cause the generated JS to compress less.
             (* if (e1) e2 else e3 --> e1 ? e2 : e3 *)
             | If_statement
                 (e1, (Expression_statement e2, _), Some (Expression_statement e3, _)) ->
                 (Expression_statement (ECond (e1, e2, e3)), loc) :: acc
             (* if (!e1) e2 --> e1 || e2 *)
             | If_statement (EUn (Not, e1), (Expression_statement e2, _), None) ->
                 (Expression_statement (EBin (Or, e1, e2)), loc) :: acc
             (* if (e1) e2 --> e1 && e2 *)
             | If_statement (e1, (Expression_statement e2, _), None) ->
                 (Expression_statement (EBin (And, e1, e2)), loc) :: acc
          *)
          | _ -> (st, loc) :: acc
        in
        (* [var] declarations are function-scoped: even in a dropped
           branch, they declare the variable for the whole function.
           Re-emit the ones mentioned in live code (without their
           initializers) so that later assignments do not reference an
           undeclared variable. Emitted after the kept branch so that
           the idents it already declares are deduplicated. *)
        match dropped with
        | None -> acc, is_var
        | Some dead ->
            let mentioned =
              match live_idents with
              | [] -> fun _ -> true
              | live :: _ -> fun id -> IdentSet.mem id (Lazy.force live)
            in
            List.fold_left
              (List.filter (hoisted_vars dead) ~f:mentioned)
              ~init:(acc, is_var)
              ~f:(fun (acc, prev_is_var) id ->
                process_one
                  acc
                  prev_is_var
                  (Variable_statement (Var, [ DeclIdent (id, None) ]))
                  loc)
      in
      (* Process statements: expands multi-declaration var statements,
         adjacency tracking for var->expr conversion, and if simplifications.
         Tail-recursive, reverses once at the end. *)
      let rec process_statements acc prev_is_var = function
        | [] -> List.rev acc
        | (st, loc) :: rest -> (
            match st with
            | Variable_statement (((Var | Let | Const) as k), l) ->
                (* Expand and process each declaration *)
                let acc, is_var =
                  List.fold_left
                    l
                    ~init:(acc, prev_is_var)
                    ~f:(fun (acc, prev_is_var) d ->
                      process_one acc prev_is_var (Variable_statement (k, [ d ])) loc)
                in
                process_statements acc is_var rest
            | _ ->
                let acc, is_var = process_one acc prev_is_var st loc in
                process_statements acc is_var rest)
      in
      process_statements [] false s
  end
