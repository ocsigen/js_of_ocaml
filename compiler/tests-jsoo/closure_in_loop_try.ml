(* A closure created in the body of a [try] inside a loop captures the
   variables of the current iteration, even when the body can only go
   back to the loop header through the exception handler.

   The loops are at toplevel so that the tests also cover the
   globalization of toplevel variables in wasm_of_ocaml. *)

(* The block creating the closure ends with a [raise]. *)

let saved_raise = Array.make 2 (fun () -> 0)

let () =
  let i = ref 0 in
  while !i < 2 do
    try
      let c = ref 0 in
      c := !i;
      saved_raise.(!i) <- (fun () -> !c);
      raise Exit
    with Exit -> incr i
  done

let%expect_test "explicit raise" =
  Printf.printf "%d %d\n" (saved_raise.(0) ()) (saved_raise.(1) ());
  [%expect {| 0 1 |}]

(* The exception is raised by a function call, in another block than
   the one creating the closure. *)

let saved_call = Array.make 2 (fun () -> 0)

let stop = ref 0

let check () =
  decr stop;
  if !stop < 0 then raise Exit

let () =
  let i = ref 0 in
  while !i < 2 do
    try
      let c = ref 0 in
      c := !i;
      saved_call.(!i) <- (fun () -> !c);
      stop := 3;
      while true do
        check ()
      done
    with Exit -> incr i
  done

let%expect_test "exception raised by a call" =
  Printf.printf "%d %d\n" (saved_call.(0) ()) (saved_call.(1) ());
  [%expect {| 0 1 |}]

(* The handler which goes back to the loop header is not the innermost
   one. *)

let saved_nested = Array.make 2 (fun () -> 0)

let () =
  let i = ref 0 in
  while !i < 2 do
    try
      try
        let c = ref 0 in
        c := !i;
        saved_nested.(!i) <- (fun () -> !c);
        raise Exit
      with Not_found -> assert false
    with Exit -> incr i
  done

let%expect_test "nested handlers" =
  Printf.printf "%d %d\n" (saved_nested.(0) ()) (saved_nested.(1) ());
  [%expect {| 0 1 |}]

(* The inner [try] returns normally. After [Poptrap], the block creating
   the closure can only reach the loop header via the outer handler. *)

let saved_poptrap = Array.make 2 (fun () -> 0)

let () =
  let i = ref 0 in
  while !i < 2 do
    try
      (try if !i < 0 then raise Exit with Exit -> assert false);
      let c = ref 0 in
      c := !i;
      saved_poptrap.(!i) <- (fun () -> !c);
      raise Exit
    with Exit -> incr i
  done

let%expect_test "raise after leaving the inner try" =
  Printf.printf "%d %d\n" (saved_poptrap.(0) ()) (saved_poptrap.(1) ());
  [%expect {| 0 1 |}]
