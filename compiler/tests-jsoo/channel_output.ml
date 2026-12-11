(* A channel with a custom output function receives all the data written
   to it, whether it is flushed explicitly, because the buffer is full or
   when the channel is closed, and nothing goes to the underlying file. *)
open Js_of_ocaml

let%expect_test "a channel flusher receives all the output" =
  let f = Filename.temp_file "flush" ".txt" in
  let oc = open_out_bin f in
  let calls = ref 0 in
  let received = Buffer.create 16 in
  Sys_js.set_channel_flusher oc (fun s ->
      incr calls;
      Buffer.add_string received s);
  output_string oc "h\195\169llo\n";
  flush oc;
  Printf.printf "after flush: %S\n" (Buffer.contents received);
  (* larger than the channel buffer *)
  let chunk = String.init 200000 (fun i -> Char.chr (i land 255)) in
  output_string oc chunk;
  output_string oc "end";
  close_out oc;
  let s = Buffer.contents received in
  Printf.printf
    "total=%d several calls=%b contents ok=%b file size=%d\n"
    (String.length s)
    (!calls > 2)
    (String.equal s ("h\195\169llo\n" ^ chunk ^ "end"))
    (In_channel.with_open_bin f In_channel.length |> Int64.to_int);
  Sys.remove f;
  [%expect
    {|
    after flush: "h\195\169llo\n"
    total=200010 several calls=true contents ok=true file size=0
    |}]
