(* Phrases compiled in one instance of this program are run in another one.

   [compile FILE] compiles the phrases without running them, and saves them.
   [run FILE] runs the saved phrases. *)

module Dynlink = Js_of_ocaml_compiler_dynlink

let content =
  {|
let s = "Hello";;
let f x = s ^ ", " ^ x;;
print_endline (f "world");;
Printf.printf "%.2f %Ld %s\n" 1.5 42L (String.concat "-" ["a"; "b"]);;
exception E of string;;
try raise (E "exn") with E s -> print_endline s;;
|}

let compile file =
  let phrases = ref [] in
  Dynlink.set_toplevel_hook (fun compiled ->
      phrases := compiled :: !phrases;
      Obj.magic 0);
  Topdirs.dir_directory "/static/cmis";
  Toploop.initialize_toplevel_env ();
  Toploop.input_name := "//toplevel//";
  let lexbuf = Lexing.from_string content in
  (try
     while true do
       let phr = !Toploop.parse_toplevel_phrase lexbuf in
       ignore (Toploop.execute_phrase false Format.std_formatter phr : bool)
     done
   with End_of_file -> ());
  let oc = open_out_bin file in
  Marshal.to_channel oc (List.rev !phrases : Dynlink.compiled list) [];
  close_out oc

let run file =
  let ic = open_in_bin file in
  let phrases : Dynlink.compiled list = Marshal.from_channel ic in
  close_in ic;
  List.iter (fun compiled -> ignore (Dynlink.run compiled)) phrases;
  flush_all ()

let () =
  match Sys.argv with
  | [| _; "compile"; file |] -> compile file
  | [| _; "run"; file |] -> run file
  | _ -> failwith "usage"
