(* Polymorphic comparison of physically equal values. For the non-total
   comparison ([=], [<], ...), physical equality implies equality for strings,
   but not for values containing [nan]. *)

let eq (a : 'a) (b : 'a) = Sys.opaque_identity a = Sys.opaque_identity b

let le (a : 'a) (b : 'a) = Sys.opaque_identity a <= Sys.opaque_identity b

let cmp (a : 'a) (b : 'a) = compare (Sys.opaque_identity a) (Sys.opaque_identity b)

let%expect_test "strings" =
  let s = Sys.opaque_identity "abc" in
  let s' = String.sub (Sys.opaque_identity "xabc") 1 3 in
  let u = Sys.opaque_identity "h\xc3\xa9\xff\x00" in
  let u' = String.concat "" [ "h\xc3"; Sys.opaque_identity "\xa9\xff\x00" ] in
  Printf.printf "%b %b %b %b\n" (eq s s) (eq s s') (eq s "abd") (eq s "");
  Printf.printf "%b %b %b\n" (eq u u) (eq u u') (eq u s);
  Printf.printf "%b %b %b\n" (le s s) (le s s') (le "abd" s);
  Printf.printf "%d %d %d %d\n" (cmp s s) (cmp s s') (cmp s "abd") (cmp u u');
  [%expect
    {|
    true true false false
    true true false
    true true false
    0 0 -1 0
    |}]

let%expect_test "strings inside blocks" =
  let s = Sys.opaque_identity "abc" in
  let s' = String.sub (Sys.opaque_identity "xabc") 1 3 in
  Printf.printf
    "%b %b %b\n"
    (eq (1, s, [ s ]) (1, s', [ s' ]))
    (eq (Some s) (Some s))
    (eq [ s; s ] [ s; "abd" ]);
  [%expect {| true true false |}]

let%expect_test "nan" =
  let f = Sys.opaque_identity nan in
  let b = Sys.opaque_identity (Some nan) in
  let a = Sys.opaque_identity [| nan |] in
  let l = Sys.opaque_identity [ "abc", nan ] in
  Printf.printf "%b %b %b %b\n" (eq f f) (eq b b) (eq a a) (eq l l);
  Printf.printf "%b %b %b %b\n" (le f f) (le b b) (le a a) (le l l);
  Printf.printf "%d %d %d %d\n" (cmp f f) (cmp b b) (cmp a a) (cmp l l);
  [%expect {|
    false false false false
    false false false false
    0 0 0 0
    |}]
