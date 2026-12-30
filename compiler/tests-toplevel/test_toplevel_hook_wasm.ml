(* The toplevel hands each phrase it compiles to the hook, which runs it. *)
let () =
  let count = ref 0 in
  Wasm_of_ocaml_compiler_dynlink.set_toplevel_hook (fun compiled ->
      incr count;
      Printf.printf "phrase %d (wasm module: %b)\n%!" !count (compiled.binary <> "");
      Wasm_of_ocaml_compiler_dynlink.run compiled);
  let content = {|
let x = 1 + 1;;
print_int (x * 21); print_newline ();;
|} in
  Topdirs.dir_directory "/static/cmis";
  Toploop.initialize_toplevel_env ();
  Toploop.input_name := "//toplevel//";
  let lexbuf = Lexing.from_string content in
  try
    while true do
      let phr = !Toploop.parse_toplevel_phrase lexbuf in
      ignore (Toploop.execute_phrase true Format.std_formatter phr : bool);
      flush_all ()
    done
  with End_of_file -> ()
