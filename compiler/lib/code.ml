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

let stats = Debug.find "stats"

let times = Debug.find "times"

module Addr = struct
  type t = int

  module Set = Int_set
  module Map = Int_trie
  module Hashtbl = Int.Hashtbl

  let to_string = string_of_int

  let zero = 0

  let pred = pred

  let succ = succ
end

module Var : sig
  type t [@@ocaml.immediate]

  val print : Format.formatter -> t -> unit

  val equal : t -> t -> bool

  val idx : t -> int

  val of_idx : int -> t

  val fresh : unit -> t

  val fresh_n : string -> t

  val fork : t -> t

  val count : unit -> int

  val compare : t -> t -> int

  val set_name : t -> ?generated:bool -> string -> unit

  val generated_name : t -> bool

  val get_name : t -> string option

  val propagate_name : t -> t -> unit

  val forget_generated_name : t -> unit

  val reset : unit -> unit

  module Set : Int_set.S with type elt = t

  module Map : Map.S with type key = t

  module Hashtbl : Hashtbl.S with type key = t

  module Tbl : sig
    type key = t

    type 'a t

    type size = unit

    val get : 'a t -> key -> 'a

    val set : 'a t -> key -> 'a -> unit

    val length : 'a t -> int

    val make : size -> 'a -> 'a t

    val iter : (key -> 'a -> unit) -> 'a t -> unit
  end

  module ISet : sig
    type elt = t

    type t

    val empty : unit -> t

    val iter : (elt -> unit) -> t -> unit

    val mem : t -> elt -> bool

    val add : t -> elt -> unit

    val remove : t -> elt -> unit

    val copy : t -> t
  end
end = struct
  module T = struct
    type t = int

    let compare : t -> t -> int = compare

    let equal (a : t) (b : t) = a = b

    let hash x = x
  end

  include T

  module Name = struct
    let names = Int.Hashtbl.create 100

    let user_defined = ref (BitSet.create' 16)

    let generated v = not (BitSet.mem !user_defined v)

    let reset () =
      Int.Hashtbl.clear names;
      user_defined := BitSet.create' 16

    let reserved = String.Hashtbl.create 100

    let () = StringSet.iter (fun s -> String.Hashtbl.add reserved s ()) Reserved.keyword

    let is_reserved s = String.Hashtbl.mem reserved s

    let merge v1 v2 =
      let n1_generated = generated v1 in
      let n2_generated = generated v2 in
      let n1_name = Int.Hashtbl.find names v1 in
      let n2_name = Int.Hashtbl.find names v2 in
      (* Prefer non-generated names over generated ones *)
      if n1_generated && not n2_generated
      then n2_name, n2_generated
      else if n2_generated && not n1_generated
      then n1_name, n1_generated
      else if String.length n1_name > String.length n2_name
      then n1_name, n1_generated
      else n2_name, n2_generated

    let set_raw v nm gen =
      Int.Hashtbl.replace names v nm;
      if gen then BitSet.unset !user_defined v else BitSet.set !user_defined v

    let propagate v v' =
      try
        let name = Int.Hashtbl.find names v in
        match Int.Hashtbl.find names v' with
        | exception Not_found -> set_raw v' name (generated v)
        | _ ->
            let name, gen = merge v v' in
            set_raw v' name gen
      with Not_found -> ()

    let sanitized = String.Hashtbl.create 100

    let sanitize nm_orig =
      let len = String.length nm_orig in
      let buf = Buffer.create (String.length nm_orig) in
      let idx = ref 0 in
      while !idx < len && not (Char.is_letter nm_orig.[!idx]) do
        incr idx
      done;
      let pending = ref false in
      if !idx >= len
      then (
        pending := true;
        idx := 0);
      for i = !idx to len - 1 do
        if Char.is_letter nm_orig.[i] || Char.is_digit nm_orig.[i]
        then (
          if !pending then Buffer.add_char buf '_';
          Buffer.add_char buf nm_orig.[i];
          pending := false)
        else pending := true
      done;
      let str = Buffer.contents buf in
      let str =
        match str, nm_orig with
        | "", ">>=" -> "symbol_bind"
        | "", ">>|" -> "symbol_map"
        | "", "^" -> "symbol_concat"
        | "", _ -> "symbol"
        | str, _ -> if is_reserved str then str ^ "$" else str
      in
      (* protect against large names *)
      let max_len = 30 in
      if String.length str > max_len then String.sub str ~pos:0 ~len:max_len else str

    let set v ?(generated = false) nm_orig =
      if String.length nm_orig > 0
      then
        let str =
          match String.Hashtbl.find_opt sanitized nm_orig with
          | Some str -> str
          | None ->
              let str = sanitize nm_orig in
              String.Hashtbl.add sanitized nm_orig str;
              str
        in
        set_raw v str generated

    let get v = Int.Hashtbl.find_opt names v

    let forget_generated_name v = if generated v then Int.Hashtbl.remove names v
  end

  let last_var = ref 0

  let reset () =
    last_var := 0;
    Name.reset ()

  let print f x =
    Format.fprintf
      f
      "v%d%s"
      x
      (match Name.get x with
      | None -> ""
      | Some nm -> "{" ^ nm ^ "}")

  let set_name = Name.set

  let generated_name i = Name.generated i

  let fresh () =
    incr last_var;
    !last_var

  let fresh_n nm =
    incr last_var;
    set_name !last_var ~generated:true nm;
    !last_var

  let count () = !last_var + 1

  let idx v = v

  let of_idx v = v

  let get_name i = Name.get i

  let propagate_name i j = Name.propagate i j

  let forget_generated_name = Name.forget_generated_name

  let fork o =
    let n = fresh () in
    propagate_name o n;
    n

  module Set = Int_set
  module Map = Map.Make (T)

  module Tbl = struct
    type 'a t = 'a array

    type key = T.t

    type size = unit

    let get t x = t.(x)

    let set t x v = t.(x) <- v

    let length t = Array.length t

    let make () v = Array.make (count ()) v

    let iter f t =
      for i = 0 to Array.length t - 1 do
        f i (Array.unsafe_get t i)
      done
  end

  module Hashtbl = Hashtbl.Make (T)

  module ISet = struct
    type t = BitSet.t

    type elt = T.t

    let iter f t = BitSet.iter ~f t

    let mem t x = BitSet.mem t x

    let add t (x : int) = BitSet.set t x

    let remove t x = BitSet.unset t x

    let copy = BitSet.copy

    let empty _v = BitSet.create' (count ())
  end
end

type cont = Addr.t * Var.t list

type field_type =
  | Non_float
  | Immediate
  | Float

type wasm_conversion =
  | Unbox_i32
  | Unbox_i64
  | Unbox_nativeint
  | Unbox_f64
  | Unbox_f32
  | Box_i32
  | Box_i64
  | Box_nativeint
  | Box_f64
  | Box_f32
  | Untag_int
  | Normalize_int
  | Tag_int

type prim =
  | Vectlength of Optimization_hint.array_kind
  | Array_get of field_type
  | Extern of string * Optimization_hint.ccall option
  | Not
  | IsInt of { variant_only : bool }
  | Eq of { int_only : bool }
  | Neq of { int_only : bool }
  | Lt
  | Le
  | Ult
  | Wasm_conversion of wasm_conversion

type array_or_not =
  | Array
  | NotArray
  | Unknown

module Block_desc = struct
  type t = int

  let none = 0

  let is_none d = d = 0

  let of_int d = d

  let to_int d = d

  let equal (a : t) b = a = b

  let print f d = Format.fprintf f "%x" d
end

module Native_string = struct
  type t =
    | Byte of string
    | Utf of Utf8_string.t

  let of_string x = Utf (Utf8_string.of_string_exn x)

  let of_bytestring x = if String.is_ascii x then of_string x else Byte x

  let equal a b =
    match a, b with
    | Byte x, Byte y -> String.equal x y
    | Utf (Utf8 x), Utf (Utf8 y) -> String.equal x y
    | Utf _, Byte _ | Byte _, Utf _ -> false
end

type constant =
  | String of string
  | NativeString of Native_string.t
  | Float of Int64.t
  | Float32 of Int64.t
  | Float_array of Int64.t array * Block_desc.t
  | Int of Targetint.t
  | Int32 of Int32.t
  | Int64 of Int64.t
  | NativeInt of Int32.t (* Native ints are 32bit on all known backends *)
  | Tuple of int * constant array * array_or_not * Block_desc.t
  | Null_

module Constant = struct
  type t = constant

  let rec equal a b =
    match a, b with
    | String a, String b -> String.equal a b
    | NativeString a, NativeString b -> Native_string.equal a b
    | Float a, Float b | Float32 a, Float32 b | Int64 a, Int64 b -> Int64.equal a b
    | Float_array (a, da), Float_array (b, db) ->
        Block_desc.equal da db && Array.equal Int64.equal a b
    | Int a, Int b -> Targetint.equal a b
    | Int32 a, Int32 b | NativeInt a, NativeInt b -> Int32.equal a b
    | Tuple (ta, a, ka, da), Tuple (tb, b, kb, db) ->
        ta = tb
        && Block_desc.equal da db
        && (match ka, kb with
          | Array, Array | NotArray, NotArray | Unknown, Unknown -> true
          | (Array | NotArray | Unknown), _ -> false)
        && Array.equal equal a b
    | Null_, Null_ -> true
    | ( ( String _
        | NativeString _
        | Float _
        | Float32 _
        | Float_array _
        | Int _
        | Int32 _
        | Int64 _
        | NativeInt _
        | Tuple _
        | Null_ )
      , _ ) -> false

  let rec ocaml_equal a b =
    match a, b with
    | String a, String b -> Some (String.equal a b)
    | NativeString a, NativeString b -> Some (Native_string.equal a b)
    | Tuple (ta, a, _, _), Tuple (tb, b, _, _) ->
        if ta <> tb || Array.length a <> Array.length b
        then Some false
        else
          let same = ref (Some true) in
          for i = 0 to Array.length a - 1 do
            match !same, ocaml_equal a.(i) b.(i) with
            | None, _ -> ()
            | _, None -> same := None
            | Some s, Some c -> same := Some (s && c)
          done;
          !same
    | Int a, Int b -> Some (Targetint.equal a b)
    | Int32 a, Int32 b -> Some (Int32.equal a b)
    | Int64 a, Int64 b -> Some (Int64.equal a b)
    | NativeInt a, NativeInt b -> Some (Int32.equal a b)
    | Float_array (a, _), Float_array (b, _) ->
        Some
          (Array.equal
             (fun f g -> Float.ieee_equal (Int64.float_of_bits f) (Int64.float_of_bits g))
             a
             b)
    | Float a, Float b ->
        Some (Float.ieee_equal (Int64.float_of_bits a) (Int64.float_of_bits b))
    | Float32 a, Float32 b ->
        Some (Float.ieee_equal (Int64.float_of_bits a) (Int64.float_of_bits b))
    | Null_, Null_ -> Some true
    | String _, NativeString _ | NativeString _, String _ -> None
    | Int _, Float _ | Float _, Int _ -> None
    | Int _, Float32 _ | Float32 _, Int _ -> None
    | Tuple ((0 | 254), _, _, _), Float_array _ -> None
    | Float_array _, Tuple ((0 | 254), _, _, _) -> None
    | ( Tuple _
      , ( String _
        | NativeString _
        | Int64 _
        | Int _
        | Int32 _
        | NativeInt _
        | Float _
        | Float32 _
        | Float_array _ ) ) -> Some false
    | ( Float_array _
      , ( String _
        | NativeString _
        | Int64 _
        | Int _
        | Int32 _
        | NativeInt _
        | Float _
        | Float32 _
        | Tuple _ ) ) -> Some false
    | ( String _
      , ( Int64 _
        | Int _
        | Int32 _
        | NativeInt _
        | Float _
        | Float32 _
        | Tuple _
        | Float_array _ ) ) -> Some false
    | ( NativeString _
      , ( Int64 _
        | Int _
        | Int32 _
        | NativeInt _
        | Float _
        | Float32 _
        | Tuple _
        | Float_array _ ) ) -> Some false
    | ( Int64 _
      , ( String _
        | NativeString _
        | Int _
        | Int32 _
        | NativeInt _
        | Float _
        | Float32 _
        | Tuple _
        | Float_array _ ) ) -> Some false
    | ( Float _
      , ( Float32 _ | String _ | NativeString _ | Float_array _ | Int64 _
        | Tuple (_, _, _, _) ) ) -> Some false
    | ( Float32 _
      , ( Float _ | String _ | NativeString _ | Float_array _ | Int64 _
        | Tuple (_, _, _, _) ) ) -> Some false
    | ( (Int _ | Int32 _ | NativeInt _)
      , (String _ | NativeString _ | Float_array _ | Int64 _ | Tuple (_, _, _, _)) ) ->
        Some false
    | Null_, _ | _, Null_ -> Some false
    (* Note: the following cases should not occur when compiling to Javascript *)
    | Int _, (Int32 _ | NativeInt _)
    | Int32 _, (Int _ | NativeInt _)
    | NativeInt _, (Int _ | Int32 _)
    | (Int32 _ | NativeInt _), (Float _ | Float32 _)
    | (Float _ | Float32 _), (Int32 _ | NativeInt _) -> None
end

type loc =
  | No
  | Before of Addr.t
  | After of Addr.t

type prim_arg =
  | Pv of Var.t
  | Pc of constant

type special = Alias_prim of string

type mutability =
  | Immutable
  | Maybe_mutable

type yielding_kind =
  | Unyielding
  | May_yield
  | Unknown

type expr =
  | Apply of
      { f : Var.t
      ; args : Var.t list
      ; exact : bool
      ; yielding : yielding_kind
      }
  | Block of int * Var.t array * array_or_not * mutability * Block_desc.t
  | Field of Var.t * int * field_type
  | Closure of
      Var.t list * cont * (Optimization_hint.closure_hint option * Parse_info.t option)
  | Constant of constant
  | Prim of prim * prim_arg list
  | Special of special

type instr =
  | Let of Var.t * expr
  | Assign of Var.t * Var.t
  | Set_field of Var.t * int * field_type * Var.t
  | Offset_ref of Var.t * int
  | Array_set of Var.t * Var.t * Var.t
  | Event of Parse_info.t

type last =
  | Return of Var.t
  | Raise of Var.t * [ `Normal | `Notrace | `Reraise ]
  | Stop
  | Branch of cont
  | Cond of Var.t * cont * cont
  | Switch of Var.t * cont array
  | Pushtrap of cont * Var.t * cont
  | Poptrap of cont

type block =
  { params : Var.t list
  ; body : instr list
  ; branch : last
  }

type program =
  { start : Addr.t
  ; blocks : block Addr.Map.t
  ; free_pc : Addr.t
  }

let noloc = No

let location_of_pc pc = Before pc
(****)

module Print = struct
  let wasm_conversion_name c =
    match c with
    | Unbox_i32 -> "unbox_i32"
    | Unbox_i64 -> "unbox_i64"
    | Unbox_nativeint -> "unbox_nativeint"
    | Unbox_f64 -> "unbox_f64"
    | Unbox_f32 -> "unbox_f32"
    | Box_i32 -> "box_i32"
    | Box_i64 -> "box_i64"
    | Box_nativeint -> "box_nativeint"
    | Box_f64 -> "box_f64"
    | Box_f32 -> "box_f32"
    | Untag_int -> "untag_int"
    | Normalize_int -> "normalize_int"
    | Tag_int -> "tag_int"

  let rec list pr f l =
    match l with
    | [] -> ()
    | [ x ] -> pr f x
    | x :: r -> Format.fprintf f "%a, %a" pr x (list pr) r

  let var_list = list Var.print

  let cont f (pc, args) = Format.fprintf f "%d (%a)" pc var_list args

  let rec constant f x =
    match x with
    | String s -> Format.fprintf f "%S" s
    | NativeString (Byte s) -> Format.fprintf f "%Sj" s
    | NativeString (Utf (Utf8 s)) -> Format.fprintf f "%Sj" s
    | Float fl -> Format.fprintf f "%.12g" (Int64.float_of_bits fl)
    | Float32 fl -> Format.fprintf f "%.9g" (Int64.float_of_bits fl)
    | Float_array (a, desc) ->
        if not (Block_desc.is_none desc) then Format.fprintf f "#%a" Block_desc.print desc;
        Format.fprintf f "[|";
        for i = 0 to Array.length a - 1 do
          if i > 0 then Format.fprintf f ", ";
          Format.fprintf f "%.12g" (Int64.float_of_bits a.(i))
        done;
        Format.fprintf f "|]"
    | Int i -> Format.fprintf f "%s" (Targetint.to_string i)
    | Int32 i -> Format.fprintf f "%ldl" i
    | Int64 i -> Format.fprintf f "%LdL" i
    | NativeInt i -> Format.fprintf f "%ldn" i
    | Tuple (tag, a, _, desc) -> (
        Format.fprintf f "<%d>" tag;
        if not (Block_desc.is_none desc) then Format.fprintf f "#%a" Block_desc.print desc;
        match Array.length a with
        | 0 -> ()
        | 1 ->
            Format.fprintf f "(";
            constant f a.(0);
            Format.fprintf f ")"
        | n ->
            Format.fprintf f "(";
            constant f a.(0);
            for i = 1 to n - 1 do
              Format.fprintf f ", ";
              constant f a.(i)
            done;
            Format.fprintf f ")")
    | Null_ -> Format.fprintf f "null"

  let arg f a =
    match a with
    | Pv x -> Var.print f x
    | Pc c -> constant f c

  let binop s =
    match s with
    | "%int_add" -> "+"
    | "%int_sub" -> "-"
    | "%int_mul" -> "*"
    | "%int_div" -> "/"
    | "%int_mod" -> "%"
    | "%int_and" -> "&"
    | "%int_or" -> "|"
    | "%int_xor" -> "^"
    | "%int_lsl" -> "<<"
    | "%int_lsr" -> ">>>"
    | "%int_asr" -> ">>"
    | _ -> raise Not_found

  let unop s =
    match s with
    | "%int_neg" -> "-"
    | _ -> raise Not_found

  let hint f h =
    match h with
    | None -> ()
    | Some h -> Format.fprintf f " [hint:%a]" Optimization_hint.print_ccall h

  let prim f p l =
    match p, l with
    | Vectlength k, [ x ] ->
        Format.fprintf
          f
          "%a.length [hint:%a]"
          arg
          x
          Optimization_hint.print
          (Optimization_hint.Hint_arraylength k)
    | Array_get Immediate, [ x; y ] -> Format.fprintf f "INT{%a[%a]}" arg x arg y
    | Array_get _, [ x; y ] -> Format.fprintf f "%a[%a]" arg x arg y
    | Extern (s, h), [ x; y ] -> (
        try Format.fprintf f "%a %s %a%a" arg x (binop s) arg y hint h
        with Not_found -> Format.fprintf f "\"%s\"(%a)%a" s (list arg) l hint h)
    | Extern (s, h), [ x ] -> (
        try Format.fprintf f "%s %a%a" (unop s) arg x hint h
        with Not_found -> Format.fprintf f "\"%s\"(%a) %a" s (list arg) l hint h)
    | Extern (s, h), _ -> Format.fprintf f "\"%s\"(%a) %a" s (list arg) l hint h
    | Not, [ x ] -> Format.fprintf f "!%a" arg x
    | IsInt _, [ x ] -> Format.fprintf f "is_int(%a)" arg x
    | Eq _, [ x; y ] -> Format.fprintf f "%a === %a" arg x arg y
    | Neq _, [ x; y ] -> Format.fprintf f "!(%a === %a)" arg x arg y
    | Lt, [ x; y ] -> Format.fprintf f "%a < %a" arg x arg y
    | Le, [ x; y ] -> Format.fprintf f "%a <= %a" arg x arg y
    | Ult, [ x; y ] -> Format.fprintf f "%a <= %a" arg x arg y
    | Wasm_conversion c, [ x ] -> Format.fprintf f "%s(%a)" (wasm_conversion_name c) arg x
    | _ -> assert false

  let special f s =
    match s with
    | Alias_prim s -> Format.fprintf f "alias %s" s

  let expr f e =
    match e with
    | Apply { f = g; args; exact; yielding } ->
        Format.fprintf
          f
          "%a%s%s(%a)"
          Var.print
          g
          (if exact then "!" else "")
          (match yielding with
          | May_yield -> "~"
          | Unyielding | Unknown -> "")
          var_list
          args
    | Block (t, a, _, mut, desc) ->
        Format.fprintf
          f
          "%s{tag=%d"
          (match mut with
          | Immutable -> "imm"
          | Maybe_mutable -> "")
          t;
        if not (Block_desc.is_none desc)
        then Format.fprintf f "; desc=%a" Block_desc.print desc;
        for i = 0 to Array.length a - 1 do
          Format.fprintf f "; %d = %a" i Var.print a.(i)
        done;
        Format.fprintf f "}"
    | Field (x, i, Non_float) -> Format.fprintf f "%a[%d]" Var.print x i
    | Field (x, i, Immediate) -> Format.fprintf f "INT{%a[%d]}" Var.print x i
    | Field (x, i, Float) -> Format.fprintf f "FLOAT{%a[%d]}" Var.print x i
    | Closure (l, c, (hint, _)) -> (
        Format.fprintf f "fun(%a){%a}" var_list l cont c;
        match hint with
        | None -> ()
        | Some h -> Format.fprintf f " [hint:%a]" Optimization_hint.print_closure_hint h)
    | Constant c -> Format.fprintf f "CONST{%a}" constant c
    | Prim (p, l) -> prim f p l
    | Special s -> special f s

  let instr f i =
    match i with
    | Let (x, e) -> Format.fprintf f "%a = %a" Var.print x expr e
    | Assign (x, y) -> Format.fprintf f "(assign) %a = %a" Var.print x Var.print y
    | Set_field (x, i, Non_float, y) ->
        Format.fprintf f "%a[%d] = %a" Var.print x i Var.print y
    | Set_field (x, i, Immediate, y) ->
        Format.fprintf f "INT{%a[%d]} = %a" Var.print x i Var.print y
    | Set_field (x, i, Float, y) ->
        Format.fprintf f "FLOAT{%a[%d]} = %a" Var.print x i Var.print y
    | Offset_ref (x, i) -> Format.fprintf f "%a[0] += %d" Var.print x i
    | Array_set (x, y, z) ->
        Format.fprintf f "%a[%a] = %a" Var.print x Var.print y Var.print z
    | Event loc -> Format.fprintf f "event %s" (Parse_info.Debug.to_string loc)

  let last f l =
    match l with
    | Return x -> Format.fprintf f "return %a" Var.print x
    | Raise (x, `Normal) -> Format.fprintf f "raise %a" Var.print x
    | Raise (x, `Reraise) -> Format.fprintf f "reraise %a" Var.print x
    | Raise (x, `Notrace) -> Format.fprintf f "raise_notrace %a" Var.print x
    | Stop -> Format.fprintf f "stop"
    | Branch c -> Format.fprintf f "branch %a" cont c
    | Cond (x, cont1, cont2) ->
        Format.fprintf f "if %a then %a else %a" Var.print x cont cont1 cont cont2
    | Switch (x, a1) ->
        Format.fprintf f "switch %a {" Var.print x;
        Array.iteri a1 ~f:(fun i c -> Format.fprintf f "int %d -> %a; " i cont c);
        Format.fprintf f "}"
    | Pushtrap (cont1, x, cont2) ->
        Format.fprintf f "pushtrap %a handler %a => %a" cont cont1 Var.print x cont cont2
    | Poptrap c -> Format.fprintf f "poptrap %a" cont c

  type xinstr =
    | Instr of instr
    | Last of last

  let block f annot pc block =
    Format.fprintf f "==== %d (%a) ====@." pc var_list block.params;
    List.iter block.body ~f:(fun i ->
        Format.fprintf f " %s %a@." (annot pc (Instr i)) instr i);
    Format.fprintf f " %s %a@." (annot pc (Last block.branch)) last block.branch;
    Format.fprintf f "@."

  let program f annot { start; blocks; _ } =
    Format.fprintf f "Entry point: %d@.@." start;
    Addr.Map.iter (block f annot) blocks
end

(****)

let fold_closures p f accu =
  Addr.Map.fold
    (fun _ block accu ->
      List.fold_left block.body ~init:accu ~f:(fun accu i ->
          match i with
          | Let (x, Closure (params, cont, (_, cloc))) -> f (Some x) params cont cloc accu
          | _ -> accu))
    p.blocks
    (f None [] (p.start, []) None accu)

(****)

let prepend ({ start; blocks; free_pc } as p) body =
  match body with
  | [] -> p
  | _ -> (
      match Addr.Map.find start blocks with
      | block ->
          { p with
            blocks = Addr.Map.add start { block with body = body @ block.body } blocks
          }
      | exception Not_found ->
          let new_start = free_pc in
          let blocks =
            Addr.Map.add new_start { params = []; body; branch = Stop } blocks
          in
          let free_pc = free_pc + 1 in
          { start = new_start; blocks; free_pc })

let empty_block = { params = []; body = []; branch = Stop }

let empty =
  let start = 0 in
  let blocks = Addr.Map.singleton start empty_block in
  { start; blocks; free_pc = start + 1 }

let is_empty p =
  match Addr.Map.cardinal p.blocks with
  | 0 -> true
  | 1 -> (
      let _, v = Addr.Map.choose p.blocks in
      match v with
      | { body; branch = Stop; params = _ } -> (
          match body with
          | ([] | [ Let (_, Prim (Extern ("caml_get_global_data", None), _)) ]) when true
            -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

let poptraps blocks pc =
  let rec loop blocks pc visited depth acc =
    if Addr.Set.mem pc visited
    then acc, visited
    else
      let visited = Addr.Set.add pc visited in
      let block = Addr.Map.find pc blocks in
      match block.branch with
      | Return _ | Raise _ | Stop -> acc, visited
      | Branch (pc', _) -> loop blocks pc' visited depth acc
      | Poptrap (pc', _) ->
          if depth = 0
          then Addr.Set.add pc' acc, visited
          else loop blocks pc' visited (depth - 1) acc
      | Pushtrap ((pc', _), _, (pc_h, _)) ->
          let acc, visited = loop blocks pc' visited (depth + 1) acc in
          let acc, visited = loop blocks pc_h visited depth acc in
          acc, visited
      | Cond (_, (pc1, _), (pc2, _)) ->
          let acc, visited = loop blocks pc1 visited depth acc in
          let acc, visited = loop blocks pc2 visited depth acc in
          acc, visited
      | Switch (_, a) ->
          let acc, visited =
            Array.fold_right
              ~init:(acc, visited)
              ~f:(fun (pc, _) (acc, visited) -> loop blocks pc visited depth acc)
              a
          in
          acc, visited
  in
  loop blocks pc Addr.Set.empty 0 Addr.Set.empty |> fst

let fold_children blocks pc f accu =
  let block = Addr.Map.find pc blocks in
  match block.branch with
  | Return _ | Raise _ | Stop -> accu
  | Branch (pc', _) | Poptrap (pc', _) -> f pc' accu
  | Pushtrap ((pc', _), _, (pc_h, _)) ->
      let accu = f pc' accu in
      let accu = f pc_h accu in
      accu
  | Cond (_, (pc1, _), (pc2, _)) ->
      let accu = f pc1 accu in
      let accu = f pc2 accu in
      accu
  | Switch (_, a1) ->
      let accu = Array.fold_right ~init:accu ~f:(fun (pc, _) accu -> f pc accu) a1 in
      accu

let fold_children_skip_try_body blocks pc f accu =
  let block = Addr.Map.find pc blocks in
  match block.branch with
  | Return _ | Raise _ | Stop -> accu
  | Branch (pc', _) | Poptrap (pc', _) -> f pc' accu
  | Pushtrap ((pc', _), _, (pc_h, _)) ->
      let accu = Addr.Set.fold f (poptraps blocks pc') accu in
      let accu = f pc_h accu in
      accu
  | Cond (_, (pc1, _), (pc2, _)) ->
      let accu = f pc1 accu in
      let accu = f pc2 accu in
      accu
  | Switch (_, a1) ->
      let accu = Array.fold_right ~init:accu ~f:(fun (pc, _) accu -> f pc accu) a1 in
      accu

type 'c fold_blocs = block Addr.Map.t -> Addr.t -> (Addr.t -> 'c -> 'c) -> 'c -> 'c

type fold_blocs_poly = { fold : 'a. 'a fold_blocs } [@@unboxed]

let traverse { fold } f pc blocks acc =
  (* Reverse the child list so blocks are visited in the same order as a
     recursive traversal. Child lists are small (typically 1-2 elements), so
     the extra cons cells are negligible compared to the map/set operations
     per block. *)
  let children pc = List.rev (fold blocks pc (fun pc l -> pc :: l) []) in
  let rec loop visited acc stack =
    match stack with
    | [] -> acc
    | (pc, []) :: rem -> loop visited (f pc acc) rem
    | (pc, pc' :: succs) :: rem ->
        if Addr.Set.mem pc' visited
        then loop visited acc ((pc, succs) :: rem)
        else
          loop (Addr.Set.add pc' visited) acc ((pc', children pc') :: (pc, succs) :: rem)
  in
  loop (Addr.Set.singleton pc) acc [ pc, children pc ]

let preorder_traverse { fold } f pc blocks acc =
  let rec loop visited acc stack =
    match stack with
    | [] -> acc
    | pc :: rem ->
        if Addr.Set.mem pc visited
        then loop visited acc rem
        else
          let visited = Addr.Set.add pc visited in
          let acc = f pc acc in
          (* Accumulate children and push via [List.rev_append] so they are
             popped in fold order, matching a recursive traversal. Child lists
             are small (typically 1-2 elements), so the extra cons cells are
             negligible compared to the map/set operations per block. *)
          let children = fold blocks pc (fun pc' s -> pc' :: s) [] in
          loop visited acc (List.rev_append children rem)
  in
  loop Addr.Set.empty acc [ pc ]

let raises_outside_handlers ?(cold = fun _ -> false) blocks pc =
  traverse
    { fold = fold_children_skip_try_body }
    (fun pc b ->
      b
      ||
      match (Addr.Map.find pc blocks).branch with
      | Raise (x, _) -> not (cold x)
      | _ -> false)
    pc
    blocks
    false

let iter_trap_scopes blocks pc ~f =
  let rec traverse pc visited traps =
    if Addr.Set.mem pc visited
    then visited
    else
      let visited = Addr.Set.add pc visited in
      f pc traps;
      let block = Addr.Map.find pc blocks in
      fold_children
        blocks
        pc
        (fun pc' visited ->
          let traps =
            match block.branch with
            | Pushtrap ((body_pc, _), _, _) when pc' = body_pc -> body_pc :: traps
            | Poptrap _ -> (
                match traps with
                | _ :: rem -> rem
                | [] -> assert false)
            | _ -> traps
          in
          traverse pc' visited traps)
        visited
  in
  ignore (traverse pc Addr.Set.empty [])

let fold_closures_innermost_first { start; blocks; _ } f accu =
  let rec visit blocks pc f accu =
    traverse
      { fold = fold_children }
      (fun pc accu ->
        let block = Addr.Map.find pc blocks in
        List.fold_left block.body ~init:accu ~f:(fun accu i ->
            match i with
            | Let (x, Closure (params, cont, (_, cloc))) ->
                let accu = visit blocks (fst cont) f accu in
                f (Some x) params cont cloc accu
            | _ -> accu))
      pc
      blocks
      accu
  in
  let accu = visit blocks start f accu in
  f None [] (start, []) None accu

let fold_closures_outermost_first { start; blocks; _ } f accu =
  let rec visit blocks pc f accu =
    traverse
      { fold = fold_children }
      (fun pc accu ->
        let block = Addr.Map.find pc blocks in
        List.fold_left block.body ~init:accu ~f:(fun accu i ->
            match i with
            | Let (x, Closure (params, cont, (_, cloc))) ->
                let accu = f (Some x) params cont cloc accu in
                visit blocks (fst cont) f accu
            | _ -> accu))
      pc
      blocks
      accu
  in
  let accu = f None [] (start, []) None accu in
  visit blocks start f accu

let rec last_instr l =
  match l with
  | [] | [ Event _ ] -> None
  | [ i ] | [ i; Event _ ] -> Some i
  | _ :: rem -> last_instr rem

(* Compute the list of variables containing the return values of each
   function *)
let return_values p =
  fold_closures
    p
    (fun name_opt _ (pc, _) _ rets ->
      match name_opt with
      | None -> rets
      | Some name ->
          let s =
            traverse
              { fold = fold_children }
              (fun pc s ->
                let block = Addr.Map.find pc p.blocks in
                match block.branch with
                | Return x -> Var.Set.add x s
                | _ -> s)
              pc
              p.blocks
              Var.Set.empty
          in
          Var.Map.add name s rets)
    Var.Map.empty

let equal p1 p2 =
  p1.start = p2.start
  && Addr.Map.equal
       (fun { params; body; branch } b ->
         List.equal ~eq:Var.equal params b.params
         && Poly.equal branch b.branch
         && List.equal ~eq:Poly.equal body b.body)
       p1.blocks
       p2.blocks

let print_to_file p =
  let file = Filename.temp_file "jsoo" "prog" in
  let oc = open_out_bin file in
  let f = Format.formatter_of_out_channel oc in
  Print.program f (fun _ _ -> "") p;
  close_out oc;
  file

let print_diff p1 p2 =
  if equal p1 p2
  then ()
  else
    let f1 = print_to_file p1 in
    let f2 = print_to_file p2 in
    ignore (Sys.command (Printf.sprintf "patdiff %s %s" f1 f2) : int)

let check_updates ~name p1 p2 ~updates =
  match equal p1 p2, updates = 0 with
  | true, true -> ()
  | false, false ->
      if false (* useful for debugging *) && updates < 5 then print_diff p1 p2
  | true, false ->
      let file = print_to_file p1 in
      Printf.eprintf
        "CHECK_UPDATES: %s: %d updates declared, but program unchanged %s\n"
        name
        updates
        file;
      assert false
  | false, true ->
      Printf.eprintf "CHECK_UPDATES: %s: no update declared, but program differs.\n" name;
      print_diff p1 p2;
      assert false

let cont_equal (pc, args) (pc', args') = pc = pc' && List.equal ~eq:Var.equal args args'

let cont_compare (pc, args) (pc', args') =
  let c = compare pc pc' in
  if c <> 0 then c else List.compare ~cmp:Var.compare args args'

let with_invariant = Debug.find "invariant"

let do_compact { blocks; start; free_pc = _ } =
  let remap =
    let max = fst (Addr.Map.max_binding blocks) in
    let a = Array.make (max + 1) 0 in
    let i = ref 0 in
    Addr.Map.iter
      (fun pc _ ->
        a.(pc) <- !i;
        incr i)
      blocks;
    a
  in
  let rewrite_cont remap (pc, args) = remap.(pc), args in
  let rewrite remap block =
    let body =
      List.map block.body ~f:(function
        | Let (x, Closure (params, cont, loc)) ->
            Let (x, Closure (params, rewrite_cont remap cont, loc))
        | i -> i)
    in
    let branch =
      match block.branch with
      | (Return _ | Raise _ | Stop) as b -> b
      | Branch c -> Branch (rewrite_cont remap c)
      | Poptrap c -> Poptrap (rewrite_cont remap c)
      | Cond (x, c1, c2) -> Cond (x, rewrite_cont remap c1, rewrite_cont remap c2)
      | Switch (x, a) -> Switch (x, Array.map a ~f:(rewrite_cont remap))
      | Pushtrap (c1, x, c2) -> Pushtrap (rewrite_cont remap c1, x, rewrite_cont remap c2)
    in
    { block with body; branch }
  in
  let blocks =
    Addr.Map.of_seq
      (Seq.map (fun (pc, b) -> remap.(pc), rewrite remap b) (Addr.Map.to_seq blocks))
  in
  let free_pc = (Addr.Map.max_binding blocks |> fst) + 1 in
  let start = remap.(start) in
  { blocks; start; free_pc }

let compact p =
  let t = Timer.make () in
  let card = Addr.Map.cardinal p.blocks in
  let max = Addr.Map.max_binding p.blocks |> fst in
  let ratio = float card /. float max *. 100. in
  let do_it = Float.(ratio < 70.) in
  let p = if do_it then do_compact p else p in
  if times () then Format.eprintf "  compact: %a@." Timer.print t;
  if stats ()
  then
    Format.eprintf
      "Stats - compact: %d/%d = %.2f%%%s@."
      card
      max
      ratio
      (if not do_it then " - ignored" else "");
  p

let used_blocks p =
  let visited = BitSet.create' p.free_pc in
  (* This function is called after many passes: we avoid looking up
     each block twice, as [fold_children] would do. *)
  let rec mark_used pc =
    if not (BitSet.mem visited pc)
    then (
      BitSet.set visited pc;
      let block = Addr.Map.find pc p.blocks in
      mark_closures block.body;
      match block.branch with
      | Return _ | Raise _ | Stop -> ()
      | Branch (pc', _) | Poptrap (pc', _) -> mark_used pc'
      | Pushtrap ((pc', _), _, (pc_h, _)) ->
          mark_used pc';
          mark_used pc_h
      | Cond (_, (pc1, _), (pc2, _)) ->
          mark_used pc1;
          mark_used pc2
      | Switch (_, a1) -> Array.iter a1 ~f:(fun (pc', _) -> mark_used pc'))
  and mark_closures body =
    match body with
    | [] -> ()
    | Let (_, Closure (_, (pc', _), _)) :: rem ->
        mark_used pc';
        mark_closures rem
    | _ :: rem -> mark_closures rem
  in
  mark_used p.start;
  visited

let check_defs = true

(* The variables read by a block, not including the ones read by the
   closures it defines *)
let iter_block_reads f block =
  let cont (_, args) = List.iter ~f args in
  List.iter block.body ~f:(fun i ->
      match i with
      | Let (_, e) -> (
          match e with
          | Apply { f = g; args; _ } ->
              f g;
              List.iter ~f args
          | Block (_, a, _, _, _) -> Array.iter ~f a
          | Field (x, _, _) -> f x
          | Closure (_, c, _) -> cont c
          | Constant _ | Special _ -> ()
          | Prim (_, l) ->
              List.iter l ~f:(fun a ->
                  match a with
                  | Pv x -> f x
                  | Pc _ -> ()))
      | Assign (_, y) -> f y
      | Set_field (x, _, _, y) ->
          f x;
          f y
      | Offset_ref (x, _) -> f x
      | Array_set (x, y, z) ->
          f x;
          f y;
          f z
      | Event _ -> ());
  match block.branch with
  | Return x | Raise (x, _) -> f x
  | Stop -> ()
  | Branch c | Poptrap c -> cont c
  | Cond (x, c1, c2) ->
      f x;
      cont c1;
      cont c2
  | Switch (x, a) ->
      f x;
      Array.iter ~f:cont a
  | Pushtrap (c1, _, c2) ->
      cont c1;
      cont c2

(* A variable [x] assigned by [Assign (x, y)] is a parameter of a block [pc]
   ending with [Pushtrap]: it holds the value of a mutable variable in the
   exception handler. Its only reads are in the arguments of the handler
   continuation of [pc], which are evaluated in the handler, and in the
   blocks reachable from the handler without going through [pc] again,
   including the closures they define, but not from the body of the [try].
   It is not assigned there. So, [Assign (x, y)] can be considered as
   passing [y] as an argument to [x], and the facts known about [x] where it
   is read remain valid until it is bound again. When the exception handler
   is removed, these assignments can be removed as well. *)
let check_assigned_variables blocks =
  let assigns =
    Addr.Map.fold
      (fun pc block acc ->
        List.fold_left block.body ~init:acc ~f:(fun acc i ->
            match i with
            | Assign (x, _) ->
                Var.Map.update
                  x
                  (fun s ->
                    Some (Addr.Set.add pc (Option.value ~default:Addr.Set.empty s)))
                  acc
            | Let _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> acc))
      blocks
      Var.Map.empty
  in
  if not (Var.Map.is_empty assigns)
  then (
    let reads =
      Addr.Map.fold
        (fun pc block acc ->
          let acc = ref acc in
          let add x =
            if Var.Map.mem x assigns
            then
              acc :=
                Var.Map.update
                  x
                  (fun s ->
                    Some (Addr.Set.add pc (Option.value ~default:Addr.Set.empty s)))
                  !acc
          in
          (match block.branch with
          | Pushtrap (cont, x, (handler_pc, args)) ->
              iter_block_reads
                add
                { block with branch = Pushtrap (cont, x, (handler_pc, [])) };
              List.iter args ~f:(fun y ->
                  if not (List.mem ~eq:Var.equal y block.params) then add y)
          | Return _ | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Poptrap _ ->
              iter_block_reads add block);
          !acc)
        blocks
        Var.Map.empty
    in
    let bound = ref Var.Set.empty in
    Addr.Map.iter
      (fun pc block ->
        match block.branch with
        | Pushtrap ((body_pc, _), _, (handler_pc, _)) ->
            let params = List.filter ~f:(fun x -> Var.Map.mem x assigns) block.params in
            if not (List.is_empty params)
            then
              let rec visit pc' visited =
                if pc' = pc || Addr.Set.mem pc' visited
                then visited
                else
                  let visited = Addr.Set.add pc' visited in
                  let visited =
                    List.fold_left
                      (Addr.Map.find pc' blocks).body
                      ~init:visited
                      ~f:(fun visited i ->
                        match i with
                        | Let (_, Closure (_, (pc'', _), _)) -> visit pc'' visited
                        | _ -> visited)
                  in
                  fold_children blocks pc' visit visited
              in
              let handler = visit handler_pc Addr.Set.empty in
              let body = visit body_pc Addr.Set.empty in
              List.iter params ~f:(fun x ->
                  assert (not (Var.Set.mem x !bound));
                  bound := Var.Set.add x !bound;
                  (match Var.Map.find_opt x reads with
                  | Some s -> assert (Addr.Set.subset s (Addr.Set.diff handler body))
                  | None -> ());
                  assert (Addr.Set.disjoint (Var.Map.find x assigns) handler))
        | Return _ | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Poptrap _ -> ())
      blocks;
    Var.Map.iter (fun x _ -> assert (Var.Set.mem x !bound)) assigns)

let invariant ({ blocks; start; _ } as p) =
  if with_invariant ()
  then (
    assert (Addr.Map.mem start blocks);
    let defs = Var.ISet.empty () in
    let check_cont (cont, args) =
      let b = Addr.Map.find cont blocks in
      assert (List.compare_lengths args b.params = 0)
    in
    let define x =
      if check_defs
      then (
        assert (not (Var.ISet.mem defs x));
        Var.ISet.add defs x)
    in
    let check_expr = function
      | Apply _ -> ()
      | Block (_, _, _, _, _) -> ()
      | Field (_, _, _) -> ()
      | Closure (l, cont, _) ->
          List.iter l ~f:define;
          check_cont cont
      | Constant _ -> ()
      | Prim (_, _) -> ()
      | Special _ -> ()
    in
    let check_instr i =
      match i with
      | Let (x, e) ->
          define x;
          check_expr e
      | Assign _ -> ()
      | Set_field (_, _i, _, _) -> ()
      | Offset_ref (_x, _i) -> ()
      | Array_set (_x, _y, _z) -> ()
      | Event _ -> ()
    in
    let rec check_events l =
      match l with
      | Event _ :: Event _ :: _ -> assert false
      | _ :: r -> check_events r
      | [] -> ()
    in
    let check_last l =
      match l with
      | Return _ -> ()
      | Raise _ -> ()
      | Stop -> ()
      | Branch cont -> check_cont cont
      | Cond (_x, cont1, cont2) ->
          assert (not (cont_equal cont1 cont2));
          check_cont cont1;
          check_cont cont2
      | Switch (_x, a1) -> Array.iteri a1 ~f:(fun _ cont -> check_cont cont)
      | Pushtrap (cont1, _x, cont2) ->
          check_cont cont1;
          check_cont cont2
      | Poptrap cont -> check_cont cont
    in
    let visited = used_blocks p in
    Addr.Map.iter
      (fun pc block ->
        assert (BitSet.mem visited pc);
        List.iter block.params ~f:define;
        List.iter block.body ~f:check_instr;
        check_events block.body;
        check_last block.branch)
      blocks;
    check_assigned_variables blocks)
