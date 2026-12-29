(* Before OCaml 5.0, [Obj.truncate] shrinks an array in place: the bound
   checks of array accesses cannot be removed in a program which uses it *)
[@@@ocaml.warning "-3"]

let test name f =
  match f () with
  | (x : int) -> Printf.printf "%s: %d\n" name x
  | exception Invalid_argument s -> Printf.printf "%s: Invalid_argument %s\n" name s

let () =
  let a = Array.make 10 1 in
  let n = Array.length a in
  Obj.truncate (Obj.repr a) 5;
  test "constant index" (fun () -> a.(7));
  test "loop" (fun () ->
      let r = ref 0 in
      for i = 0 to n - 1 do
        r := !r + a.(i)
      done;
      !r);
  Printf.printf "length: %d\n" (Array.length a)
