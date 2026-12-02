(* Same as [Location.report_exception] before OCaml 5.7. Since then, it
   prints an additional blank line after the error. *)
let report_exception ppf x =
  let rec loop n x =
    match Location.error_of_exn x with
    | None -> raise x
    | Some `Already_displayed -> ()
    | Some (`Ok err) -> Location.print_report ppf err
    | exception x when n > 0 -> loop (n - 1) x
  in
  loop 5 x

let () =
  let content =
    {|
let () = print_endline "hello";;
1+1;;
1+;;
Missing_module.f;;
let y = float 1 /. float 3;;
"abc" < "def";;
|}
  in
  Clflags.debug := true;
  Topdirs.dir_directory "/static/cmis";
  Toploop.initialize_toplevel_env ();
  Toploop.input_name := "//toplevel//";
  let lexbuf = Lexing.from_string content in
  while true do
    try
      Location.reset ();
      let phr = !Toploop.parse_toplevel_phrase lexbuf in
      let res = Toploop.execute_phrase true Format.std_formatter phr in
      flush_all ();
      if not res then raise Exit
    with
    | End_of_file -> exit 0
    | x -> report_exception Format.std_formatter x
  done
