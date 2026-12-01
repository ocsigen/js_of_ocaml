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
   where its value is unchanged, and not captured by a closure.

   A loop can pass values to the code that follows, typically an
   accumulator ([let s = ref 0 in for ... do s := !s + ... done; !s]):

   {[
     if(hi < lo)
       var r = x;
     else{
       var s = x, i = lo;
       for(;;){
         var v = ...;
         if(hi === i){var r = v; break;}
         s = v;
         i = i + 1 | 0;
       }
     }
   ]}

   The variable [s] holds the accumulator during the loop, and [r]
   afterwards. This is turned into

   {[
     for(var s = x, i = lo; i <= hi; i++){var v = ...; s = v;}
     var r = s;
   ]}

   The copy [s = v] is now performed by the last iteration as well, so
   that [s] has the expected value after the loop, whether the loop is
   entered or not. *)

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
class count tbl delta =
  object
    inherit Js_traverse.iter

    method! ident i =
      match i with
      | V x -> tbl.(Var.idx x) <- tbl.(Var.idx x) + delta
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

let ( let* ) o f = Option.bind o ~f

let guard b = if b then Some () else None

let rec map_opt l ~f =
  match l with
  | [] -> Some []
  | x :: r ->
      let* y = f x in
      let* r = map_opt r ~f in
      Some (y :: r)

(* An assignment of a simple expression to a variable: [var x = e]
   ([decl] is [true]) or [x = e] *)
type assignment =
  { var : Var.t
  ; value : J.expression
  ; decl : bool
  }

(* A sequence of such assignments *)
let assignments (l : J.statement_list) =
  let* l =
    map_opt l ~f:(fun (s, _) ->
        match s with
        | J.Variable_statement (Var, decls) ->
            map_opt decls ~f:(fun (d : J.variable_declaration) ->
                match d with
                | DeclIdent (V var, Some (value, _)) when simple value ->
                    Some { var; value; decl = true }
                | _ -> None)
        | Expression_statement (EBin (Eq, EVar (V var), value)) when simple value ->
            Some [ { var; value; decl = false } ]
        | _ -> None)
  in
  Some (List.concat l)

let statement_of_assignment { var; value; decl } : J.statement * J.location =
  ( (if decl
     then Variable_statement (Var, [ DeclIdent (V var, Some (value, N)) ])
     else Expression_statement (EBin (Eq, EVar (V var), value)))
  , N )

let block ((s : J.statement), loc) =
  match s with
  | Block l -> l
  | _ -> [ s, loc ]

(* The end of the loop body *)
type tail =
  { i : Var.t  (** The loop variable *)
  ; up : bool  (** Whether we are counting up *)
  ; a : J.expression
  ; b : J.expression
        (** The two sides of the exit test (the caller checks that one of
            them is the loop variable) *)
  ; exits : assignment list  (** Assignments performed when leaving the loop *)
  ; exit_stmts : J.statement_list  (** The corresponding statements *)
  ; copies : assignment list  (** Assignments performed before the next iteration *)
  ; copy_stmts : J.statement_list  (** The corresponding statements *)
  }

(* The end of the loop body: the exit test, some assignments for the
   next iteration, and the update of the loop variable,

   {[
     ...; if(a === b){var r = v; break;} s = v; i = i + 1 | 0;
   ]}

   The update can also be [i = i - 1 | 0] or [i = i + -1 | 0], and the
   [break] may mention the label of the loop. Usually, there is no
   assignment and the exit is just [if(a === b) break;]. Returns a
   description of the end of the body, and the rest of the body. *)
let split_body ~label body =
  match List.rev body with
  | ( J.Expression_statement
        (EBin (Eq, EVar (V i), EBin (Bor, EBin (op, EVar (V i'), ENum n), ENum zero)))
    , _ )
    :: rem
    when Var.equal i i' && J.Num.is_zero zero ->
      let* up =
        match op with
        | Plus when J.Num.is_one n -> Some true
        | Plus when J.Num.equal n minus_one -> Some false
        | Minus when J.Num.is_one n -> Some false
        | _ -> None
      in
      let rec split_copies acc (l : J.statement_list) =
        match l with
        | ((Expression_statement (EBin (Eq, EVar (V _), e)), _) as s) :: rem when simple e
          -> split_copies (s :: acc) rem
        | _ -> acc, l
      in
      let copy_stmts, rem = split_copies [] rem in
      let* copies = assignments copy_stmts in
      let* test, exit, rem =
        match rem with
        | (If_statement (test, exit, None), _) :: rem -> Some (test, exit, rem)
        | _ -> None
      in
      let* exit_stmts =
        match List.rev (block exit) with
        | (Break_statement lab', _) :: exit_stmts
          when match lab' with
               | None -> true
               | Some _ -> Option.equal J.Label.equal lab' label ->
            Some (List.rev exit_stmts)
        | _ -> None
      in
      let* exits = assignments exit_stmts in
      let* a, b =
        match test with
        | EBin (EqEqEq, a, b) -> Some (a, b)
        | EUn (Not, (EVar (V _) as a)) ->
            (* [!i] is a test against zero *)
            Some (a, J.ENum (J.Num.of_targetint Targetint.zero))
        | _ -> None
      in
      Some ({ i; up; a; b; exits; exit_stmts; copies; copy_stmts }, List.rev rem)
  | _ -> None

(* An infinite loop [label: for(;;){body}]. Returns the label, the
   body and the location of the [for] statement. *)
let infinite_loop ((s : J.statement), loc) =
  match s with
  | For_statement (Left None, None, None, (Block body, _)) -> Some (None, body, loc)
  | Labelled_statement
      (lab, (For_statement (Left None, None, None, (Block body, _)), loop_loc)) ->
      Some (Some lab, body, loop_loc)
  | _ -> None

(* How the loop is guarded *)
type guard =
  | Unguarded  (** The loop is always entered *)
  | Guarded of
      { test : J.expression
      ; negated : bool
            (** The loop is entered when the test holds, or when it does
                not *)
      ; skipped : J.statement_list
            (** What is done instead when the loop is not entered *)
      }

(* Check that the loop of body [body], preceded by the declarations
   [decls], is a counting loop. [tbl] gives the number of occurrences
   of each variable in the program. Each step below either recognizes a
   part of the pattern or checks a condition under which the rewrite is
   correct; we give up as soon as one fails. Returns the loop variable,
   its direction, the bound, the new body, and the assignments to
   perform after the loop. *)
let counting_loop tbl ~guarded ~decls ~label body =
  (* The body ends with the exit test and the update of [i] *)
  let* { i; up; a; b; exits; exit_stmts; copies; copy_stmts }, body =
    split_body ~label body
  in
  let var_i = J.EVar (V i) in
  (* The exit test compares [i] with the bound [hi], which is evaluated
     at each iteration *)
  let* hi = if same a var_i then Some b else if same b var_i then Some a else None in
  let* () = guard (simple hi && not (same hi var_i)) in
  (* The initial value of a variable is given by its declaration *)
  let initial_value x =
    List.find_map decls ~f:(fun (d : J.variable_declaration) ->
        match d with
        | DeclIdent (V y, Some (e, _)) when Var.equal x y -> Some e
        | _ -> None)
  in
  let* lo = initial_value i in
  let* skipped =
    match guarded with
    | Guarded { test; negated; skipped } ->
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
           counting down, written either way round. When the test is
           negated, this is [hi < lo] or [hi > lo]. *)
        let* () =
          guard
            (match (test : J.expression), up, negated with
            | EBin ((Le | LeInt), l, h), true, false
            | EBin ((Ge | GeInt), h, l), true, false
            | EBin ((Ge | GeInt), l, h), false, false
            | EBin ((Le | LeInt), h, l), false, false
            | EBin ((Lt | LtInt), h, l), true, true
            | EBin ((Gt | GtInt), l, h), true, true
            | EBin ((Gt | GtInt), h, l), false, true
            | EBin ((Lt | LtInt), l, h), false, true -> same l lo && same h hi
            | _ -> false)
        in
        (* When the loop is not entered, we only assign the variables
           which are assigned when leaving the loop *)
        let* skipped = assignments skipped in
        let* () =
          guard
            (List.compare_lengths skipped exits = 0
            && List.for_all skipped ~f:(fun { var; _ } ->
                List.exists exits ~f:(fun e -> Var.equal var e.var)))
        in
        Some (Some skipped)
    | Unguarded -> (
        (* Without a guard, the loop is always entered, so the test of
           the loop has to hold for the first iteration. We only deal
           with constant bounds: this is when the guard is optimized
           away. *)
        match lo, hi with
        | ENum lo, ENum hi -> (
            match J.Num.to_targetint_opt lo, J.Num.to_targetint_opt hi with
            | Some lo, Some hi ->
                let* () = guard Targetint.(if up then lo <= hi else hi <= lo) in
                Some None
            | _ -> None)
        | _ -> None)
  in
  (* A [continue] would now perform the update *)
  let* () = guard (not (Js_simpl.continues_loop ~label body)) in
  (* [scan_body]: the body, without the exit test, what follows it, and
     the update.
     [scan_tail]: the assignments at the end of the body.
     [scan_rest]: the declarations before the loop. *)
  let scan_body = new scan in
  scan_body#statements body;
  let scan_tail = new scan in
  scan_tail#statements exit_stmts;
  scan_tail#statements copy_stmts;
  let scan_rest = new scan in
  scan_rest#statements [ J.Variable_statement (Var, decls), J.N ];
  let* () = guard (not scan_body#unknown) in
  (* The loop variable and the bound are not modified *)
  let frozen x = not (scan_body#assigned x || scan_tail#assigned x) in
  let* () =
    guard
      (frozen i
      &&
      match hi with
      | EVar (V h) -> frozen h
      | _ -> true)
  in
  (* Whether all the occurrences of a variable in the program are
     accounted for: the variable is only used by the loop, and it is
     not captured by a closure, which could be called after the loop. *)
  let local x n =
    (not (scan_body#captured x))
    && tbl.(Var.idx x) = scan_body#count x + scan_tail#count x + scan_rest#count x + n
  in
  (* This holds for the loop variable. Besides the body and the
     declarations, it occurs three times: once in the exit test and
     twice in the update [i = i + 1 | 0]. *)
  let* () = guard (local i 3) in
  (* The assignments [s = v] at the end of the body are now performed
     by the last iteration as well. So, these variables should only be
     used by the loop. *)
  let* () = guard (List.for_all copies ~f:(fun { var; _ } -> local var 0)) in
  (* The value [v] of a variable [r] assigned when leaving the loop
     ([r = v]) has to be available after the loop, and this has to be
     the right value when the loop is not entered. *)
  let copied x = List.exists copies ~f:(fun c -> Var.equal c.var x) in
  let when_skipped { var; decl; _ } value =
    match skipped with
    | None -> Some ()
    | Some skipped ->
        let* s = List.find_opt skipped ~f:(fun s -> Var.equal var s.var) in
        guard (Bool.equal decl s.decl && same value s.value)
  in
  let* after =
    map_opt exits ~f:(fun ({ value; _ } as exit) ->
        match
          match value with
          | EVar (V v) when not (copied v) ->
              List.find_opt copies ~f:(fun c -> same c.value value)
          | _ -> None
        with
        | Some { var = s; _ } ->
            (* The value is also assigned to a variable [s] for the
               next iteration ([s = v]), and it is not modified in
               between: [r = s]. When the loop is not entered, [s]
               still has its initial value. *)
            let* () =
              guard (List.length (List.filter copies ~f:(fun c -> Var.equal c.var s)) = 1)
            in
            let* () =
              match skipped with
              | None -> Some ()
              | Some _ ->
                  let* init = initial_value s in
                  when_skipped exit init
            in
            Some { exit with value = EVar (V s) }
        | None ->
            (* The value remains the same during the whole loop *)
            let* () =
              guard
                (match value with
                | EVar (V v) -> (not (Var.equal v i)) && frozen v
                | _ -> true)
            in
            let* () = when_skipped exit value in
            Some exit)
  in
  let after = List.map ~f:statement_of_assignment after in
  (* Keep the table up to date, for the enclosing loops: we remove the
     initial test [lo <= hi], if any, and the test and the update of
     the new loop ([i <= hi; i++]) mention the loop variable only
     twice. The assignments performed when leaving the loop, or when
     the loop is not entered, are replaced by the ones after the
     loop. *)
  let forget (e : J.expression) =
    match e with
    | EVar (V x) -> tbl.(Var.idx x) <- tbl.(Var.idx x) - 1
    | _ -> ()
  in
  (match guarded with
  | Guarded { skipped; _ } ->
      forget lo;
      forget hi;
      (new count tbl (-1))#statements skipped
  | Unguarded -> ());
  forget var_i;
  (new count tbl (-1))#statements exit_stmts;
  (new count tbl 1)#statements after;
  Some (i, up, hi, body @ copy_stmts, after)

(* The loop [label: for(init; i <= hi; i++){body}], followed by some
   assignments *)
let for_loop ~init ~label ~loop_loc ~loc (i, up, hi, body, after) =
  let var_i = J.EVar (V i) in
  let test = J.EBin ((if up then LeInt else GeInt), var_i, hi) in
  let update = J.EUn ((if up then IncrA else DecrA), var_i) in
  let loop = J.For_statement (init, Some test, Some update, (J.Block body, J.N)) in
  (match label with
  | None -> loop, loc
  | Some lab -> J.Labelled_statement (lab, (loop, loop_loc)), loc)
  :: after

(* Rewrite the statement [s] if it is a guarded counting loop:
   [if(test){var decls; label: for(;;){body}}]. There can be an [else]
   branch, and the two branches can be the other way round. Returns the
   statements [s] is replaced with. *)
let rewrite_guarded tbl ((s : J.statement), loc) =
  let rewrite test ~negated loop skipped =
    let rec split acc (l : J.statement_list) =
      match l with
      | (Variable_statement (Var, decls), _) :: rem -> split (decls :: acc) rem
      | [ loop ] -> Some (List.concat (List.rev acc), loop)
      | _ -> None
    in
    let* decls, loop = split [] (block loop) in
    let* label, body, loop_loc = infinite_loop loop in
    let skipped =
      match skipped with
      | Some s -> block s
      | None -> []
    in
    let guarded = Guarded { test; negated; skipped } in
    let* res = counting_loop tbl ~guarded ~decls ~label body in
    Some (for_loop ~init:(Right (Var, decls)) ~label ~loop_loc ~loc res)
  in
  match s with
  | If_statement (test, s1, None) -> rewrite test ~negated:false s1 None
  | If_statement (test, s1, Some s2) -> (
      match rewrite test ~negated:false s1 (Some s2) with
      | Some _ as res -> res
      | None -> rewrite test ~negated:true s2 (Some s1))
  | _ -> None

(* Rewrite the statement [s], which follows the declarations [decls],
   if it is a counting loop with constant bounds, which has no guard:
   [var decls; label: for(;;){body}]. Returns the declarations to keep
   before the loop and the statements [s] is replaced with: the
   declaration of the loop variable is moved into the loop when it is
   the last one. *)
let rewrite_unguarded tbl decls s =
  let* label, body, loop_loc = infinite_loop s in
  let* ((i, _, _, _, _) as res) =
    counting_loop tbl ~guarded:Unguarded ~decls ~label body
  in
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
            | Some ([], l) -> rewrite (List.rev_append l acc) rem
            | Some (decls, l) ->
                rewrite
                  (List.rev_append l ((J.Variable_statement (Var, decls), loc) :: acc))
                  rem
            | None -> rewrite (d :: acc) l')
        | s :: rem -> (
            match rewrite_guarded tbl s with
            | Some l -> rewrite (List.rev_append l acc) rem
            | None -> rewrite (s :: acc) rem)
      in
      rewrite [] (super#statements l)
  end

let f p =
  let tbl = Array.make (Var.count ()) 0 in
  (new count tbl 1)#program p;
  (new for_loops tbl)#program p
