(* Closure and ref defined inside a [try] body that only exits by raising an
   exception caught by an enclosing loop. Both [Freevars.find_loops_in_closure]
   (used by Wasm [Globalize]) and [Freevars.f_mutable] (used by JS [Generate])
   must recognize the [try] body as being inside the loop. *)

let saved = Array.make 2 (fun () -> 0)

let i = ref 0

let () =
  while !i < 2 do
    try
      let c = ref 0 in
      c := !i;
      saved.(!i) <- (fun () -> !c);
      raise Exit
    with Exit -> incr i
  done;
  Printf.printf "%d %d\n" (saved.(0) ()) (saved.(1) ())

(* Nested [try] inside a loop where the inner body raises to the outer handler *)
let saved2 = Array.make 2 (fun () -> 0)

let j = ref 0

let () =
  while !j < 2 do
    try
      try
        let c = ref 0 in
        c := !j + 10;
        saved2.(!j) <- (fun () -> !c);
        raise Exit
      with Not_found -> ()
    with Exit -> incr j
  done;
  Printf.printf "%d %d\n" (saved2.(0) ()) (saved2.(1) ())
