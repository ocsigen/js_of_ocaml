(* JavaScript-specific assumptions of the range analysis *)

external js_expr : string -> 'a = "caml_js_expr"

external to_bytestring : 'a -> string = "caml_string_of_jsbytes"

external ba_create :
     ('a, 'b) Bigarray.kind
  -> 'c Bigarray.layout
  -> int array
  -> ('a, 'b, 'c) Bigarray.Array1.t = "caml_ba_create"

let test name f =
  match f () with
  | s -> Printf.printf "%s: %s\n" name s
  | exception Invalid_argument s -> Printf.printf "%s: Invalid_argument %s\n" name s

let count = Array.make 256 0

let histogram s =
  for i = 0 to String.length s - 1 do
    let c = Char.code s.[i] in
    count.(c) <- count.(c) + 1
  done

(* A string converted from JavaScript can contain characters above 255, so
   that a character code is not always a valid index of a table of size 256 *)
let () =
  test "character above 255" (fun () ->
      histogram (to_bytestring (js_expr "'a\\u4e2d'"));
      "no exception");
  Printf.printf "table size: %d\n" (Array.length count)

(* Lengths which do not fit in 32 bits are rejected *)
let () =
  let len : int = js_expr "0x80000001" in
  test "large bytes" (fun () ->
      let b = Bytes.create len in
      Bytes.unsafe_set b 0 'a';
      string_of_int (Bytes.length b));
  test "large bigarray" (fun () ->
      string_of_int
        (Bigarray.Array1.dim
           (ba_create Bigarray.Int8_unsigned Bigarray.C_layout [| len |])))

(* A value of type [int] coming from JavaScript may be outside the range of
   integers: the operations which convert their operands to 32-bit integers
   do not see its actual value, and it cannot be assumed to lie between
   [min_int] and [max_int] *)
let table = Array.make 8 1

let shift x = if x >= 0 then table.(x lsr 28) else 0

let div x = if x >= 0 then table.(x / 0x10000000) else 0

let sign x = if x < 0 then table.((x asr 31) + 8) else 0

let direct x = if x >= 0 then table.(x) else 0

let () =
  let big : int = js_expr "0x80000005" in
  let small : int = js_expr "-0x10000000000" in
  let test name f x = test name (fun () -> string_of_int (f x)) in
  test "shift of a large integer" shift big;
  test "division of a large integer" div big;
  test "sign of a small integer" sign small;
  test "large index" direct big
