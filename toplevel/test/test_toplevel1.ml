let () = Js_of_ocaml_toplevel.Direct.initialize ()

let () =
  (* Remove standard location from paths. We want the toplevel to only
     rely on embed cmis *)
  Load_path.reset ();
  Topdirs.dir_directory "/static/cmis"

let fmt = Format.std_formatter

let () =
  (* A line can be output in several pieces: only prefix its beginning *)
  let at_bol = ref true in
  let prefix () = if !at_bol then print_string "<ERR>: " in
  Js_of_ocaml.Sys_js.set_channel_flusher stderr (fun str ->
      let rec iter = function
        | [] -> ()
        | [ "" ] -> ()
        | [ x ] ->
            prefix ();
            print_string x;
            at_bol := false
        | x :: xs ->
            prefix ();
            print_string x;
            print_char '\n';
            at_bol := true;
            iter xs
      in
      iter (String.split_on_char '\n' str))

let () =
  Js_of_ocaml_toplevel.Direct.execute
    true
    ~pp_code:fmt
    ~highlight_location:(fun _ -> ())
    fmt
    {|
external parseInt : float -> int = "parseInt"
let f = 3.14
let () = Printf.printf "parseInt(%f) = %d\n" f (parseInt f);;
|}

let () =
  Js_of_ocaml_toplevel.Direct.execute
    true
    ~pp_code:fmt
    ~highlight_location:(fun _ -> ())
    fmt
    {|
let () = print_endline "hello";;
1+;;|}

let () =
  Js_of_ocaml_toplevel.Direct.execute
    true
    ~pp_code:fmt
    ~highlight_location:(fun _ -> ())
    fmt
    {|
let () =
  let regex = Re.compile Re.(seq [str "//"; rep print ]) in
  Printf.printf "%b\n%!" (Re.execp regex "// a C comment");
  Printf.printf "%b\n%!" (Re.execp ~pos:1 regex "// a C comment");;
|}
