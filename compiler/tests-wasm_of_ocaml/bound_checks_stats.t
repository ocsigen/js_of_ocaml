The range analysis removes the bound checks of the accesses whose index is
known to be valid, and only those. The accesses of `bound_checks.ml` are
checked at run time; here we check which checks are removed: all the checks
of `removed.ml`, and none of `kept.ml`. Only a single compilation unit is
compiled at a time, so that the result does not depend on the standard
library. The full analysis is only performed from `--opt 2`; a cheaper
one, which removes fewer checks, is used with `--opt 1`.

  $ cat > removed.ml <<'EOF2'
  > let sum a =
  >   let r = ref 0 in
  >   for i = 0 to Array.length a - 1 do
  >     r := !r + a.(i)
  >   done;
  >   !r
  > 
  > let sum_float (a : float array) =
  >   let r = ref 0. and i = ref 0 in
  >   while !i < Array.length a do
  >     r := !r +. a.(!i);
  >     incr i
  >   done;
  >   !r
  > 
  > let count s =
  >   let n = ref 0 in
  >   for i = 0 to String.length s - 1 do
  >     if s.[i] = 'e' then incr n
  >   done;
  >   !n
  > 
  > let get a pos = if pos < 0 || pos >= Array.length a then 0 else a.(pos)
  > 
  > let iter f a =
  >   for i = 0 to Array.length a - 1 do
  >     f a.(i)
  >   done
  > 
  > let down a =
  >   let r = ref 0 in
  >   for i = Array.length a - 1 downto 0 do
  >     r := !r + a.(i)
  >   done;
  >   !r
  > 
  > let down_while s =
  >   let n = ref 0 and i = ref (String.length s - 1) in
  >   while !i >= 0 do
  >     if s.[!i] = 'e' then incr n;
  >     decr i
  >   done;
  >   !n
  > 
  > let ne_loop s =
  >   let rec loop i n =
  >     if i <> String.length s then loop (i + 1) (if s.[i] = 'a' then n + 1 else n) else n
  >   in
  >   loop 0 0
  > 
  > let ne_while a =
  >   let i = ref 0 and r = ref 0 in
  >   while !i <> Array.length a do
  >     r := !r + a.(!i);
  >     incr i
  >   done;
  >   !r
  > 
  > let masked a x = if x land 15 < Array.length a then a.(x land 15) else 0
  > 
  > type t = { data : int array; extra : int }
  > 
  > let same_field n i =
  >   let get t i =
  >     let i = i land 7 in
  >     if i < Array.length t.data then t.data.(i) else 0
  >   in
  >   get { data = Array.make n 0; extra = 0 } i
  >   + get { data = Array.make (n + 1) 0; extra = 0 } i
  > 
  > let created n =
  >   let p = Array.make n 0 in
  >   for i = 0 to n - 1 do
  >     p.(i) <- i * i
  >   done;
  >   let b = Bytes.create n in
  >   for i = 0 to n - 1 do
  >     Bytes.set b i 'x'
  >   done;
  >   p, b
  > 
  > let table x =
  >   let t = Array.make 16 0 in
  >   t.(x land 15)
  > 
  > let hex x = "0123456789abcdef".[x land 15]
  > 
  > let literal k =
  >   let d = [| 1; 2; 3; 4 |] in
  >   d.(k land 3)
  > 
  > let last s = if String.length s > 0 then s.[String.length s - 1] else ' '
  > 
  > let before_last a =
  >   let n = Array.length a in
  >   if n - 2 >= 0 then a.(n - 2) else 0
  > 
  > let next_element a i =
  >   let i = i land 255 in
  >   if i < Array.length a - 1 then a.(i + 1) else 0
  > 
  > let first a = if Array.length a > 0 then a.(0) else 0
  > 
  > let third a = if Array.length a > 2 then a.(2) else 0
  > 
  > let first_char s = if String.length s > 0 then s.[0] else ' '
  > 
  > let four s i = if String.length s >= 4 then s.[i land 3] else ' '
  > 
  > let literal_element x = [| x; x + 1; x + 2 |].(1)
  > 
  > let created_element n =
  >   let a = Array.make ((n land 7) + 4) 0 in
  >   a.(3)
  > 
  > let unrolled a =
  >   let n = Array.length a in
  >   let r = ref 0 and i = ref 0 in
  >   while !i + 3 < n do
  >     r := !r + a.(!i) + a.(!i + 1) + a.(!i + 2) + a.(!i + 3);
  >     i := !i + 4
  >   done;
  >   while !i < n do
  >     r := !r + a.(!i);
  >     incr i
  >   done;
  >   !r
  > 
  > let unrolled_rec a =
  >   let n = Array.length a in
  >   let rec loop i r =
  >     if i + 1 < n then loop (i + 2) (r + a.(i) + a.(i + 1)) else r
  >   in
  >   loop 0 0
  > 
  > (* A literal array of 8 constants is a copy of a constant *)
  > let constants = [| 1l; 2l; 3l; 4l; 5l; 6l; 7l; 8l |]
  > 
  > let constant_table i = constants.(i land 7)
  > 
  > let count_board () =
  >   (* The arrays of arrays are local: exported, they could be modified *)
  >   let board = [| [| 0; 1; 1; 0 |]; [| 1; 1; 1; 1 |]; [| 0; 1; 1; 0 |] |] in
  >   let n = ref 0 in
  >   for i = 0 to 2 do
  >     for j = 0 to 3 do
  >       n := !n + board.(i).(j)
  >     done
  >   done;
  >   !n
  > 
  > let sum_table np =
  >   let float_tables =
  >     [| [| 1.; 2.; 3.; 4.; 5.; 6.; 7.; 8. |]; [| 1.; 2.; 3.; 4.; 5.; 6.; 7.; 8.; 9. |] |]
  >   in
  >   let t = float_tables.(np land 1) in
  >   let r = ref 0. in
  >   for k = 0 to 7 do
  >     r := !r +. t.(k)
  >   done;
  >   !r
  > 
  > let after_lt a =
  >   let n = Array.length a - 1 in
  >   if n >= 0
  >   then (
  >     let i = ref 0 in
  >     while !i < n do
  >       incr i
  >     done;
  >     a.(!i))
  >   else 0
  > 
  > let after_le a =
  >   let n = Array.length a - 2 in
  >   if n >= 0
  >   then (
  >     let i = ref 0 in
  >     while !i <= n do
  >       incr i
  >     done;
  >     a.(!i))
  >   else 0
  > 
  > let after_gt a =
  >   let j = ref (Array.length a - 1) in
  >   if !j >= 0
  >   then (
  >     while !j > 0 do
  >       decr j
  >     done;
  >     a.(!j))
  >   else 0
  > 
  > let bound_below_length a lo hi =
  >   if lo >= 0
  >   then
  >     if hi < Array.length a
  >     then
  >       if lo < hi
  >       then (
  >         let i = ref lo in
  >         while !i < hi do
  >           incr i
  >         done;
  >         a.(!i))
  >       else 0
  >     else 0
  >   else 0
  > 
  > let assigned_in_try f j =
  >   (* The values assigned to [i] are bounded by the conditions where they
  >      are assigned *)
  >   let a = Array.make 11 0 in
  >   let i = ref 0 in
  >   try
  >     if j >= 0 then if j < 10 then i := j;
  >     f a;
  >     0
  >   with Exit -> a.(!i + 1)
  > 
  > let assigned_index a f j =
  >   (* [i] is not assigned anymore once the handler is entered *)
  >   let i = ref 0 in
  >   try
  >     if j >= 0 then i := j;
  >     f ();
  >     0
  >   with Exit -> if !i < Array.length a then a.(!i) else 0
  > 
  > (* Many accesses with the same index, computed each time: only some of
  >    the variables holding it are recorded, which must not prevent the
  >    checks from being removed *)
  > let many_accesses a i =
  >   let r = ref 0 in
  >   if i land 7 < Array.length a
  >   then (
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + a.(i land 7);
  >     r := !r + 1);
  >   !r
  > 
  > (* The length is computed for each test: the latest facts are used *)
  > let nested_lengths (a : int array) =
  >   let acc = ref 0 in
  >   if Array.length a > 0 then begin acc := !acc + a.(0);
  >   if Array.length a > 1 then begin acc := !acc + a.(1);
  >   if Array.length a > 2 then begin acc := !acc + a.(2);
  >   if Array.length a > 3 then begin acc := !acc + a.(3);
  >   if Array.length a > 4 then begin acc := !acc + a.(4);
  >   if Array.length a > 5 then begin acc := !acc + a.(5);
  >   if Array.length a > 6 then begin acc := !acc + a.(6);
  >   if Array.length a > 7 then begin acc := !acc + a.(7);
  >   if Array.length a > 8 then begin acc := !acc + a.(8);
  >   if Array.length a > 9 then begin acc := !acc + a.(9);
  >   if Array.length a > 10 then begin acc := !acc + a.(10);
  >   if Array.length a > 11 then begin acc := !acc + a.(11);
  >   if Array.length a > 12 then begin acc := !acc + a.(12);
  >   if Array.length a > 13 then begin acc := !acc + a.(13);
  >   if Array.length a > 14 then begin acc := !acc + a.(14);
  >   if Array.length a > 15 then begin acc := !acc + a.(15);
  >   if Array.length a > 16 then begin acc := !acc + a.(16);
  >   if Array.length a > 17 then begin acc := !acc + a.(17);
  >   if Array.length a > 18 then begin acc := !acc + a.(18);
  >   if Array.length a > 19 then begin acc := !acc + a.(19);
  >   end; end; end; end; end; end; end; end; end; end; end; end; end; end; end; end; end; end; end; end;
  >   !acc
  > 
  > (* The kind and layout are constants, so that the type of the bigarray
  >    is known whatever the version of OCaml (see bound_checks_hints.t) *)
  > external ba_create :
  >   ('a, 'b) Bigarray.kind -> 'c Bigarray.layout -> int array -> ('a, 'b, 'c) Bigarray.Array1.t
  >   = "caml_ba_create"
  > 
  > let bigarray_sum n =
  >   let b = ba_create Bigarray.Int8_unsigned Bigarray.C_layout [| n |] in
  >   let r = ref 0 and i = ref 0 in
  >   while !i < Bigarray.Array1.dim b do
  >     r := !r + b.{!i};
  >     incr i
  >   done;
  >   !r
  > 
  > let bigarray_for n =
  >   (* The dimension has no known range, but the counter is less than it
  >      when incremented *)
  >   let b = ba_create Bigarray.Int8_unsigned Bigarray.C_layout [| n |] in
  >   let r = ref 0 in
  >   for i = 0 to Bigarray.Array1.dim b - 1 do
  >     r := !r + b.{i}
  >   done;
  >   !r
  > 
  > let bigarray_fill n =
  >   let b = ba_create Bigarray.Float64 Bigarray.C_layout [| n |] in
  >   let i = ref 0 in
  >   while !i < Bigarray.Array1.dim b do
  >     b.{!i} <- 1.;
  >     incr i
  >   done;
  >   b
  > EOF2
  $ cat > kept.ml <<'EOF2'
  > let too_far a =
  >   let r = ref 0 in
  >   for i = 0 to Array.length a do
  >     r := !r + a.(i)
  >   done;
  >   !r
  > 
  > let other_array a b =
  >   let r = ref 0 in
  >   for i = 0 to Array.length a - 1 do
  >     r := !r + b.(i)
  >   done;
  >   !r
  > 
  > let string_too_far s pos = if pos <= String.length s then s.[pos] else ' '
  > 
  > let decremented a =
  >   let c = ref 0 in
  >   let dec = Sys.opaque_identity (fun () -> decr c) in
  >   dec ();
  >   if !c < Array.length a then a.(!c) else 0
  > 
  > let variable_bound a short =
  >   let r = ref 0 in
  >   let rec loop i =
  >     let arr = if i < 3 then a else short in
  >     let hi = Array.length arr - 1 in
  >     if i <> hi
  >     then (
  >       if i >= 0 then r := !r + arr.(i);
  >       loop (i + 1))
  >   in
  >   loop (-1);
  >   !r
  > 
  > let down_from_length a =
  >   let r = ref 0 in
  >   for i = Array.length a downto 0 do
  >     r := !r + a.(i)
  >   done;
  >   !r
  > 
  > let down_wrapping a n =
  >   (* [i] can wrap around: [i >= 0] at the access is not enough *)
  >   let r = ref 0 in
  >   let rec loop i n =
  >     if n > 0
  >     then (
  >       if i >= 0 then r := !r + a.(i);
  >       loop (i - 1) (n - 1))
  >   in
  >   loop (Array.length a - 1) n;
  >   !r
  > 
  > let ne_from_param s i0 =
  >   (* [i0] may be larger than the length *)
  >   let rec loop i n =
  >     if i <> String.length s then loop (i + 1) (if s.[i] = 'a' then n + 1 else n) else n
  >   in
  >   loop i0 0
  > 
  > let next s i =
  >   (* [i + 1] wraps around if [i] is [max_int] *)
  >   if i >= 0 && i + 1 < String.length s then s.[i + 1] else ' '
  > 
  > let masked_other a x = if x land 15 < Array.length a then a.(x land 31) else 0
  > 
  > type u = { mutable mdata : int array; mextra : int }
  > 
  > let mutable_field n i =
  >   let get t i =
  >     let i = i land 7 in
  >     if i < Array.length t.mdata
  >     then (
  >       t.mdata <- [||];
  >       t.mdata.(i))
  >     else 0
  >   in
  >   get { mdata = Array.make n 0; mextra = 0 } i
  >   + get { mdata = Array.make (n + 1) 0; mextra = 0 } i
  > 
  > let created_too_far n =
  >   let p = Array.make n 0 in
  >   for i = 0 to n do
  >     p.(i) <- i
  >   done;
  >   p
  > 
  > let table_too_far x =
  >   let t = Array.make 16 0 in
  >   t.(x land 31)
  > 
  > let hex_too_far x = "0123456789abcdef".[x land 31]
  > 
  > let next_element_too_far a i =
  >   let i = i land 255 in
  >   if i < Array.length a then a.(i + 1) else 0
  > 
  > let before_last_too_far a =
  >   let n = Array.length a in
  >   if n - 1 >= 0 then a.(n - 2) else 0
  > 
  > let guarded_bound a =
  >   (* The loop bound is only computed when [n > 10]: [i <= n - 1] does not
  >      hold when [a] is empty *)
  >   let n = Array.length a in
  >   let rec loop i r =
  >     let r = r + a.(i) in
  >     if n > 10
  >     then (
  >       let hi = n - 1 in
  >       if i <> hi then loop (i + 1) r else r)
  >     else r
  >   in
  >   loop 0 0
  > 
  > let fourth a = if Array.length a > 2 then a.(3) else 0
  > 
  > let eight s i = if String.length s >= 4 then s.[i land 7] else ' '
  > 
  > let unrolled_too_far a =
  >   let n = Array.length a in
  >   let r = ref 0 and i = ref 0 in
  >   while !i + 2 < n do
  >     r := !r + a.(!i + 3);
  >     incr i
  >   done;
  >   !r
  > 
  > let offset_wrapping a i =
  >   (* [i + 1] wraps around if [i] is [max_int] *)
  >   if i >= 0 && i + 1 < Array.length a then a.(i) else 0
  > 
  > let constants = [| 1l; 2l; 3l; 4l; 5l; 6l; 7l; 8l |]
  > 
  > let constant_table_too_far i = constants.(i land 15)
  > 
  > let offset_down_wrapping a i =
  >   (* [i - 1] wraps around if [i] is [min_int] *)
  >   if i < 50 then if i - 1 >= 0 then if i < Array.length a then a.(i) else 0 else 0
  >   else 0
  > 
  > let offset_not_dominating a i =
  >   (* The fact about [i + 1] only holds in one branch *)
  >   if i >= 0
  >   then
  >     let r = if i + 1 < Array.length a then 1 else 0 in
  >     r + a.(i)
  >   else 0
  > 
  > let unrolled_other_array a b =
  >   let r = ref 0 and i = ref 0 in
  >   while !i + 3 < Array.length a do
  >     r := !r + b.(!i + 3);
  >     i := !i + 4
  >   done;
  >   !r
  > 
  > let dup_unknown (a : int array) = (Obj.obj (Obj.dup (Obj.repr a)) : int array).(0)
  > 
  > let row_too_far i =
  >   let rows = [| [| 0; 1; 1; 0 |]; [| 1; 1; 1 |] |] in
  >   rows.(i land 3).(3)
  > 
  > let modified_row i j =
  >   let rows = [| [| 0; 1; 1; 0 |]; [| 1; 1; 1; 1 |] |] in
  >   rows.(i land 3) <- [||];
  >   rows.(j land 3).(3)
  > 
  > let row_of_param x i = [| x; [| 1; 2; 3; 4 |] |].(i land 3).(3)
  > 
  > let after_lt_empty a =
  >   (* The loop is not entered when [a] is empty *)
  >   let n = Array.length a - 1 in
  >   let i = ref 0 in
  >   while !i < n do
  >     incr i
  >   done;
  >   a.(!i)
  > 
  > let after_le_too_far a =
  >   let n = Array.length a - 1 in
  >   if n >= 0
  >   then (
  >     let i = ref 0 in
  >     while !i <= n do
  >       incr i
  >     done;
  >     a.(!i))
  >   else 0
  > 
  > let after_gt_empty a =
  >   let j = ref (Array.length a - 1) in
  >   while !j > 0 do
  >     decr j
  >   done;
  >   a.(!j)
  > 
  > let after_ge a =
  >   (* [j] is -1 after the loop *)
  >   let j = ref (Array.length a - 1) in
  >   if !j >= 0
  >   then (
  >     while !j >= 0 do
  >       decr j
  >     done;
  >     a.(!j))
  >   else 0
  > 
  > let bound_at_length a hi =
  >   (* [i <= hi <= Array.length a] *)
  >   if hi <= Array.length a
  >   then
  >     if hi > 0
  >     then (
  >       let i = ref 0 in
  >       while !i < hi do
  >         incr i
  >       done;
  >       a.(!i))
  >     else 0
  >   else 0
  > 
  > let mixed_guards a k =
  >   (* Incremented while [i <> n] or while [i <= n]: [i] may exceed [n] *)
  >   let n = Array.length a - 1 in
  >   if n >= 0
  >   then
  >     let rec loop i k =
  >       let x = a.(i) in
  >       if k > 0
  >       then if i <> n then loop (i + 1) (k - 1) else x
  >       else if i <= n
  >       then loop (i + 1) (k - 1)
  >       else x
  >     in
  >     loop 0 k
  >   else 0
  > 
  > let modified_by_blit i j =
  >   let rows = [| [| 0; 1; 1; 0 |]; [| 1; 1; 1; 1 |] |] in
  >   Array.blit [| [||] |] 0 rows (i land 1) 1;
  >   rows.(j land 3).(3)
  > 
  > let modified_by_closure i j =
  >   let rows = [| [| 0; 1; 1; 0 |]; [| 1; 1; 1; 1 |] |] in
  >   let f = Sys.opaque_identity (fun () -> rows.(i land 3) <- [||]) in
  >   f ();
  >   rows.(j land 3).(3)
  > 
  > let row_maybe_empty c j =
  >   let rows = [| (if c then [| 1; 2; 3; 4 |] else [||]) |] in
  >   rows.(j land 3).(3)
  > 
  > let assigned_in_try_too_far f j =
  >   let a = Array.make 11 0 in
  >   let i = ref 0 in
  >   try
  >     if j >= 0 then if j < 11 then i := j;
  >     f a;
  >     0
  >   with Exit -> a.(!i + 1)
  > 
  > let assigned_index_too_far a f j =
  >   let i = ref 0 in
  >   try
  >     if j >= 0 then i := j;
  >     f ();
  >     0
  >   with Exit -> if !i <= Array.length a then a.(!i) else 0
  > 
  > let guarded_bound_wraps a n i0 =
  >   (* The range of the bound [n - 1], computed when [n > 10], does not
  >      apply to [y]: [y + 1] may wrap around *)
  >   let y = n - 1 in
  >   let j = y + 1 in
  >   if j < Array.length a && i0 >= 0 && i0 <= y
  >   then (
  >     let i = ref i0 in
  >     let r = ref 0 in
  >     while
  >       r := !r + a.(!i);
  >       n > 10 && !i <> n - 1
  >     do
  >       incr i
  >     done;
  >     !r)
  >   else -1
  > 
  > external ba_create :
  >   ('a, 'b) Bigarray.kind -> 'c Bigarray.layout -> int array -> ('a, 'b, 'c) Bigarray.Array1.t
  >   = "caml_ba_create"
  > 
  > let bigarray_too_far n =
  >   let b = ba_create Bigarray.Int8_unsigned Bigarray.C_layout [| n |] in
  >   let r = ref 0 and i = ref 0 in
  >   while !i <= Bigarray.Array1.dim b do
  >     r := !r + b.{!i};
  >     incr i
  >   done;
  >   !r
  > 
  > let bigarray_fortran n =
  >   (* The indices of a Fortran layout bigarray start from 1 *)
  >   let b = ba_create Bigarray.Int8_unsigned Bigarray.Fortran_layout [| n |] in
  >   let r = ref 0 and i = ref 0 in
  >   while !i < Bigarray.Array1.dim b do
  >     r := !r + b.{!i};
  >     incr i
  >   done;
  >   !r
  > 
  > let constant_too_far x = "abc".[x land 3]
  > EOF2
  $ ocamlc -c removed.ml kept.ml
  $ wasm_of_ocaml compile --opt 2 --debug stats --debug bound-checks removed.cmo -o removed.wasmo 2>&1 | grep -c ': kept'
  0
  [1]
  $ wasm_of_ocaml compile --opt 2 --debug stats removed.cmo -o removed.wasmo 2>&1 | grep 'bound checks'
  Stats - bound checks removed: 75 arrays, 8 strings, 3 bigarrays
  $ wasm_of_ocaml compile --opt 2 --debug bound-checks kept.cmo -o kept.wasmo 2>&1 | grep -c ': removed'
  0
  [1]
  $ wasm_of_ocaml compile --opt 2 --debug bound-checks kept.cmo -o kept.wasmo 2>&1 | grep -c ': kept'
  51

  $ wasm_of_ocaml compile --debug stats removed.cmo -o removed.wasmo 2>&1 | grep 'bound checks'
  Stats - bound checks removed: 69 arrays, 8 strings, 1 bigarrays

The JavaScript backend removes the same checks, except for two of them. In
JavaScript, an integer which is not computed by the generated code (here, a
function parameter) may be any number, so that a fact only bounds it on one
side: the analysis does not track such a bound through a loop whose bound
is a parameter (`bound_below_length`) or through an assignment
(`assigned_index`). Bigarray accesses are only specialized with the
bytecode hints of OCaml 5.6, so that their number depends on the OCaml
version (see `bound_checks_hints.t`).

  $ js_of_ocaml compile --opt 2 --debug stats --debug bound-checks removed.cmo -o removed.js 2>&1 | grep -c ': kept'
  2
  $ js_of_ocaml compile --opt 2 --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks' | sed 's/, [0-9]* bigarrays//'
  Stats - bound checks removed: 73 arrays, 8 strings
  $ js_of_ocaml compile --opt 2 --debug bound-checks kept.cmo -o kept.js 2>&1 | grep -c ': removed'
  0
  [1]
  $ js_of_ocaml compile --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks'
  Stats - bound checks removed: 67 arrays, 8 strings, 0 bigarrays

With effect handlers, the analysis runs on the program after the CPS
transformation. Still, no check of `kept.ml` is removed.

  $ js_of_ocaml compile --opt 2 --effects=cps --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks' | sed 's/, [0-9]* bigarrays//'
  Stats - bound checks removed: 71 arrays, 8 strings
  $ js_of_ocaml compile --opt 2 --effects=cps --debug bound-checks kept.cmo -o kept.js 2>&1 | grep -c ': removed'
  0
  [1]
  $ js_of_ocaml compile --opt 2 --effects=double-translation --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks' | sed 's/, [0-9]* bigarrays//'
  Stats - bound checks removed: 73 arrays, 8 strings
  $ js_of_ocaml compile --opt 2 --effects=double-translation --debug bound-checks kept.cmo -o kept.js 2>&1 | grep -c ': removed'
  0
  [1]

An access whose check is removed is compiled to a plain array access.

  $ cat > loop.ml <<'EOF2'
  > let sum a =
  >   let r = ref 0 in
  >   for i = 0 to Array.length a - 1 do
  >     r := !r + a.(i)
  >   done;
  >   !r
  > EOF2
  $ ocamlc -c loop.ml
  $ js_of_ocaml compile --opt 2 --pretty loop.cmo -o loop.js
  $ sed -n '/function(/,/return/p' loop.js
         function(c){
          var d = c.length - 2 | 0, b = 0;
          if(d >= 0){
           var a = 0;
           for(;;){b = b + c[a + 1] | 0; if(d === a) break; a = a + 1 | 0;}
          }
          return b;
  $ js_of_ocaml compile --opt 2 --pretty --disable int-range loop.cmo -o loop.js
  $ sed -n '/function(/,/return/p' loop.js
         function(c){
          var d = c.length - 2 | 0, b = 0;
          if(d >= 0){
           var a = 0;
           for(;;){
            b = b + runtime.caml_check_bound(c, a)[a + 1] | 0;
            if(d === a) break;
            a = a + 1 | 0;
           }
          }
          return b;
