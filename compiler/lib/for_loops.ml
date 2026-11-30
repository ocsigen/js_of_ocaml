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

(* An OCaml loop [for i = lo to hi do ... done] is compiled to

   {[
     if(lo <= hi){
       var i = lo;
       for(;;){...; if(hi === i) break; i = i + 1 | 0;}
     }
   ]}

   We turn it into [for(var i = lo; i <= hi; i++){...}].

   When both bounds are constants, there is no guard, as the loop is
   known to be entered: [var i = 0; for(;;){...}] is turned into
   [for(var i = 0; i <= 2; i++){...}].

   The loop variable ends up being incremented once more, without
   wrapping around. This is fine when it is only used in the loop body,
   where its value is unchanged, and not captured by a closure. *)

open! Stdlib
module J = Javascript
module Var = Code.Var

(* The binary operators which assign their left operand *)
let is_assign (op : J.binop) =
  match op with
  | Eq
  | StarEq
  | SlashEq
  | ModEq
  | PlusEq
  | MinusEq
  | LslEq
  | AsrEq
  | LsrEq
  | BandEq
  | BxorEq
  | BorEq
  | OrEq
  | AndEq
  | ExpEq
  | CoalesceEq -> true
  | _ -> false

(* Number of occurrences of each variable in the whole program,
   nested functions included. Comparing it with the occurrences found
   in a loop tells whether a variable is used outside of this loop. *)
class count tbl =
  object
    inherit Js_traverse.iter

    method! ident i =
      match i with
      | V x -> tbl.(Var.idx x) <- tbl.(Var.idx x) + 1
      | S _ -> ()
  end

(* Scan some statements, to find how many times each variable occurs
   outside of nested functions, which variables occur in nested
   functions, and which variables are assigned.

   This is used to check that the loop variable and the bound are left
   alone by the loop body. The pass runs on the output of [Generate],
   so these checks are not expected to fail; they make the pass safe
   without relying on how the code is generated. *)
class scan =
  object
    inherit Js_traverse.iter as super

    (* Whether we are inside a nested function or class *)
    val mutable in_fun = false

    (* Occurrences outside of nested functions *)
    val counts = Var.Hashtbl.create 16

    (* Variables occurring in a nested function *)
    val mutable captured = Var.Set.empty

    (* Variables which are declared or assigned, at any depth *)
    val mutable assigned = Var.Set.empty

    val mutable unknown = false

    method count x = try Var.Hashtbl.find counts x with Not_found -> 0

    method captured x = Var.Set.mem x captured

    method assigned x = Var.Set.mem x assigned

    (* Some assignments were not understood *)
    method unknown = unknown

    method! ident id =
      match id with
      | V x ->
          if in_fun
          then captured <- Var.Set.add x captured
          else
            Var.Hashtbl.replace
              counts
              x
              (1 + try Var.Hashtbl.find counts x with Not_found -> 0)
      | S _ -> ()

    method! fun_decl d =
      let old = in_fun in
      in_fun <- true;
      super#fun_decl d;
      in_fun <- old

    method! class_decl d =
      let old = in_fun in
      in_fun <- true;
      super#class_decl d;
      in_fun <- old

    (* A declaration counts as an assignment, even without an
       initializer: a [let] in the body would shadow the variable. *)
    method! variable_declaration k d =
      (match d with
      | DeclIdent (V x, _) -> assigned <- Var.Set.add x assigned
      | DeclIdent (S _, _) -> ()
      | DeclPattern _ -> unknown <- true);
      super#variable_declaration k d

    method! statement s =
      (match s with
      | ForIn_statement _ | ForOf_statement _ | ForAwaitOf_statement _ -> unknown <- true
      | Function_declaration (V x, _) | Class_declaration (V x, _) ->
          assigned <- Var.Set.add x assigned
      | _ -> ());
      super#statement s

    (* Assignments to a property ([a[i] = e], [a.f = e]) or to a
       variable which is not one of ours (a name rather than a
       [Code.Var.t]) do not modify any of our variables. Other targets
       are not expected. *)
    method! expression e =
      (match e with
      | EBin (op, EVar (V x), _) when is_assign op -> assigned <- Var.Set.add x assigned
      | EBin (op, (EVar (S _) | EAccess _ | EDot _), _) when is_assign op -> ()
      | EBin (op, _, _) when is_assign op -> unknown <- true
      | EUn ((IncrA | DecrA | IncrB | DecrB), EVar (V x)) ->
          assigned <- Var.Set.add x assigned
      | EUn ((IncrA | DecrA | IncrB | DecrB), (EVar (S _) | EAccess _ | EDot _)) -> ()
      | EUn ((IncrA | DecrA | IncrB | DecrB), _) -> unknown <- true
      | _ -> ());
      super#expression e
  end

(* Expressions which can be evaluated at any time, any number of times:
   a loop bound is now evaluated at each iteration, and an initial value
   even when the loop is not entered. *)
let simple (e : J.expression) =
  match e with
  | EVar (V _) | ENum _ -> true
  | _ -> false

(* Equality of simple expressions *)
let same (e : J.expression) (e' : J.expression) =
  match e, e' with
  | EVar (V x), EVar (V y) -> Var.equal x y
  | ENum n, ENum n' -> J.Num.equal n n'
  | _ -> false

let minus_one = J.Num.neg (J.Num.of_targetint Targetint.one)

(* The end of the loop body: the exit test and the update of the loop
   variable,

   {[
     ...; if(a === b) break; i = i + 1 | 0;
   ]}

   The update can also be [i = i - 1 | 0] or [i = i + -1 | 0], and the
   [break] may mention the label of the loop. Returns the loop
   variable, its direction ([true] when counting up), the two sides
   [a] and [b] of the test (the caller checks that one of them is the
   loop variable), and the rest of the body. *)
let split_body ~label body =
  match List.rev body with
  | ( J.Expression_statement
        (EBin (Eq, EVar (V i), EBin (Bor, EBin (op, EVar (V i'), ENum n), ENum zero)))
    , _ )
    :: rem
    when Var.equal i i' && J.Num.is_zero zero -> (
      let up =
        match op with
        | Plus when J.Num.is_one n -> Some true
        | Plus when J.Num.equal n minus_one -> Some false
        | Minus when J.Num.is_one n -> Some false
        | _ -> None
      in
      match up, rem with
      | Some up, (If_statement (test, (Break_statement lab', _), None), _) :: rem
        when match lab' with
             | None -> true
             | Some _ -> Option.equal J.Label.equal lab' label -> (
          match test with
          | EBin (EqEqEq, a, b) -> Some (i, up, a, b, List.rev rem)
          | EUn (Not, (EVar (V _) as a)) ->
              (* [!i] is a test against zero *)
              Some (i, up, a, J.ENum (J.Num.of_targetint Targetint.zero), List.rev rem)
          | _ -> None)
      | _ -> None)
  | _ -> None

let ( let* ) o f = Option.bind o ~f

let guard b = if b then Some () else None

(* An infinite loop [label: for(;;){body}]. Returns the label, the
   body and the location of the [for] statement. *)
let infinite_loop ((s : J.statement), loc) =
  match s with
  | For_statement (Left None, None, None, (Block body, _)) -> Some (None, body, loc)
  | Labelled_statement
      (lab, (For_statement (Left None, None, None, (Block body, _)), loop_loc)) ->
      Some (Some lab, body, loop_loc)
  | _ -> None

(* Check that the loop of body [body], preceded by the declarations
   [decls], is a counting loop. The loop is guarded by [test], if any.
   [tbl] gives the number of occurrences of each variable in the
   program. Each step below either recognizes a part of the pattern or
   checks a condition under which the rewrite is correct; we give up as
   soon as one fails. Returns the loop variable, its direction, the
   bound, and the body without the exit test and the update. *)
let counting_loop tbl ~test ~decls ~label body =
  (* The body ends with the exit test and the update of [i] *)
  let* i, up, a, b, body = split_body ~label body in
  let var_i = J.EVar (V i) in
  (* The exit test compares [i] with the bound [hi], which is evaluated
     at each iteration *)
  let* hi = if same a var_i then Some b else if same b var_i then Some a else None in
  let* () = guard (simple hi && not (same hi var_i)) in
  (* The initial value [lo] of [i] is given by its declaration *)
  let* lo =
    List.find_map decls ~f:(fun (d : J.variable_declaration) ->
        match d with
        | DeclIdent (V x, Some (e, _)) when Var.equal x i -> Some e
        | _ -> None)
  in
  let* () =
    match test with
    | Some test ->
        (* The declarations are now performed even if the loop is not
           entered *)
        let* () =
          guard
            (List.for_all decls ~f:(fun (d : J.variable_declaration) ->
                 match d with
                 | DeclIdent (_, None) -> true
                 | DeclIdent (_, Some (e, _)) -> simple e
                 | DeclPattern _ -> false))
        in
        (* The test guarding the loop is the test of the loop for the
           first iteration: [lo <= hi] when counting up, [lo >= hi] when
           counting down, written either way round *)
        guard
          (match (test : J.expression), up with
          | EBin ((Le | LeInt), l, h), true
          | EBin ((Ge | GeInt), h, l), true
          | EBin ((Ge | GeInt), l, h), false
          | EBin ((Le | LeInt), h, l), false -> same l lo && same h hi
          | _ -> false)
    | None -> (
        (* Without a guard, the loop is always entered, so the test of
           the loop has to hold for the first iteration. We only deal
           with constant bounds: this is when the guard is optimized
           away. *)
        match lo, hi with
        | ENum lo, ENum hi -> (
            match J.Num.to_targetint_opt lo, J.Num.to_targetint_opt hi with
            | Some lo, Some hi -> guard Targetint.(if up then lo <= hi else hi <= lo)
            | _ -> None)
        | _ -> None)
  in
  (* A [continue] would now perform the update *)
  let* () = guard (not (Js_simpl.continues_loop ~label body)) in
  (* [scan_body]: the body, without the exit test and the update.
     [scan_rest]: the declarations before the loop. *)
  let scan_body = new scan in
  scan_body#statements body;
  let scan_rest = new scan in
  scan_rest#statements [ J.Variable_statement (Var, decls), J.N ];
  let* () = guard (not scan_body#unknown) in
  (* The loop variable and the bound are not modified *)
  let frozen x = not (scan_body#assigned x) in
  let* () =
    guard
      (frozen i
      &&
      match hi with
      | EVar (V h) -> frozen h
      | _ -> true)
  in
  (* The loop variable is only used by the loop: all its occurrences in
     the program are accounted for. Besides the body and the
     declarations, it occurs three times: once in the exit test and
     twice in the update [i = i + 1 | 0]. A closure must not capture
     it either, as it could be called after the loop. *)
  let* () =
    guard
      ((not (scan_body#captured i))
      && tbl.(Var.idx i) = scan_body#count i + scan_rest#count i + 3)
  in
  (* Keep the table up to date, for the enclosing loops: we remove the
     initial test [lo <= hi], if any, and the test and the update of
     the new loop ([i <= hi; i++]) mention the loop variable only
     twice. *)
  let forget (e : J.expression) =
    match e with
    | EVar (V x) -> tbl.(Var.idx x) <- tbl.(Var.idx x) - 1
    | _ -> ()
  in
  if Option.is_some test
  then (
    forget lo;
    forget hi);
  forget var_i;
  Some (i, up, hi, body)

(* The loop [label: for(init; i <= hi; i++){body}] *)
let for_loop ~init ~label ~loop_loc ~loc (i, up, hi, body) =
  let var_i = J.EVar (V i) in
  let test = J.EBin ((if up then LeInt else GeInt), var_i, hi) in
  let update = J.EUn ((if up then IncrA else DecrA), var_i) in
  let loop = J.For_statement (init, Some test, Some update, (J.Block body, J.N)) in
  match label with
  | None -> loop, loc
  | Some lab -> J.Labelled_statement (lab, (loop, loop_loc)), loc

(* Rewrite the statement [s] if it is a guarded counting loop:
   [if(test){var decls; label: for(;;){body}}] *)
let rewrite_guarded tbl ((s : J.statement), loc) =
  match s with
  | If_statement (test, (Block l, _), None) ->
      let rec split acc (l : J.statement_list) =
        match l with
        | (Variable_statement (Var, decls), _) :: rem -> split (decls :: acc) rem
        | [ loop ] -> Some (List.concat (List.rev acc), loop)
        | _ -> None
      in
      let* decls, loop = split [] l in
      let* label, body, loop_loc = infinite_loop loop in
      let* res = counting_loop tbl ~test:(Some test) ~decls ~label body in
      Some (for_loop ~init:(Right (Var, decls)) ~label ~loop_loc ~loc res)
  | _ -> None

(* Rewrite the statement [s], which follows the declarations [decls],
   if it is a counting loop with constant bounds, which has no guard:
   [var decls; label: for(;;){body}]. Returns the declarations to keep
   before the loop and the new loop: the declaration of the loop
   variable is moved into the loop when it is the last one. *)
let rewrite_unguarded tbl decls s =
  let* label, body, loop_loc = infinite_loop s in
  let* ((i, _, _, _) as res) = counting_loop tbl ~test:None ~decls ~label body in
  let decls, init =
    match List.rev decls with
    | (J.DeclIdent (V x, _) as d) :: rem when Var.equal x i ->
        List.rev rem, J.Right (J.Var, [ d ])
    | _ -> decls, J.Left None
  in
  Some (decls, for_loop ~init ~label ~loop_loc ~loc:(snd s) res)

(* Statements are rewritten bottom-up: the loops nested in a loop are
   rewritten before the loop itself. *)
class for_loops tbl =
  object
    inherit Js_traverse.map as super

    method! statements l =
      let rec rewrite acc (l : J.statement_list) =
        match l with
        | [] -> List.rev acc
        | ((Variable_statement (Var, decls), loc) as d) :: (s :: rem as l') -> (
            match rewrite_unguarded tbl decls s with
            | Some ([], s) -> rewrite (s :: acc) rem
            | Some (decls, s) ->
                rewrite (s :: (J.Variable_statement (Var, decls), loc) :: acc) rem
            | None -> rewrite (d :: acc) l')
        | s :: rem ->
            rewrite
              ((match rewrite_guarded tbl s with
               | Some s -> s
               | None -> s)
              :: acc)
              rem
      in
      rewrite [] (super#statements l)
  end

let f p =
  let tbl = Array.make (Var.count ()) 0 in
  (new count tbl)#program p;
  (new for_loops tbl)#program p
