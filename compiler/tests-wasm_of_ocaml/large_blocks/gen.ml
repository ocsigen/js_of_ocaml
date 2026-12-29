(* Two full chunks of 10,000 fields and a partial one *)
let n = 20_001

let array name elt =
  Printf.printf "let %s = [|" name;
  for i = 0 to n - 1 do
    if i mod 10 = 0 then print_string "\n  ";
    Printf.printf "%s; " (elt i)
  done;
  print_string "\n|]\n\n"

let () =
  print_string "let x = Sys.opaque_identity 0\n\n";
  print_string "let y = Sys.opaque_identity 0.\n\n";
  (* Constant block *)
  array "const_ints" string_of_int;
  (* Constant block, some fields of which are set by initialization code
     (long strings are not constant expressions) *)
  array "const_strings" (fun i ->
      if i mod 5000 = 0
      then Printf.sprintf "%S" (Printf.sprintf "%0100d" i)
      else Printf.sprintf "%S" (string_of_int i));
  (* Constant float array *)
  array "const_floats" (Printf.sprintf "%d.");
  (* Block allocated at run time *)
  array "ints" (Printf.sprintf "x + %d");
  (* Float array allocated at run time *)
  array "floats" (Printf.sprintf "y +. %d.");
  print_string
    {|let check name a f =
  let a = Sys.opaque_identity a in
  let ok = ref true in
  Array.iteri (fun i v -> if v <> f i then ok := false) a;
  Printf.printf "%s: %d %b\n" name (Array.length a) !ok

let () =
  check "const_ints" const_ints (fun i -> i);
  check "const_strings" const_strings (fun i ->
      if i mod 5000 = 0 then Printf.sprintf "%0100d" i else string_of_int i);
  check "const_floats" const_floats float_of_int;
  check "ints" ints (fun i -> i);
  check "floats" floats float_of_int
|}
