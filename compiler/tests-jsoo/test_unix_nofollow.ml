(* [Unix.O_NOFOLLOW] (OCaml 5.6): opening a symlink must fail instead of
   following it. Where the flag cannot be honoured (QuickJS, node on
   Windows, WASI, whose hosts do not all honour the lookup flags of
   [path_open]), [Unix.openfile] raises EINVAL, like native OCaml on
   Windows. *)
[@@@if ocaml_version >= (5, 6, 0)]

let open_nofollow path =
  match Unix.openfile path [ Unix.O_RDONLY; Unix.O_NOFOLLOW ] 0 with
  | fd ->
      Unix.close fd;
      "opened"
  | exception Unix.Unix_error (Unix.EINVAL, _, _) -> "EINVAL"
  | exception Unix.Unix_error (_, _, _) -> "failed"

let%expect_test
    ("O_NOFOLLOW regular file" [@when (not quickjs) && (not wasi) && not win32]) =
  let f = Filename.temp_file "jsoo_nofollow" ".dat" in
  Printf.printf "file: %s\n" (open_nofollow f);
  Sys.remove f;
  [%expect {| file: opened |}]

let%expect_test ("O_NOFOLLOW symlink" [@when (not quickjs) && (not wasi) && not win32]) =
  let f = Filename.temp_file "jsoo_nofollow" ".dat" in
  let l = Filename.temp_file "jsoo_nofollow" ".lnk" in
  Sys.remove l;
  Unix.symlink (Filename.basename f) l;
  Printf.printf "symlink: %s\n" (open_nofollow l);
  (* without the flag, the symlink is followed *)
  let fd = Unix.openfile l [ Unix.O_RDONLY ] 0 in
  Unix.close fd;
  print_endline "plain open: ok";
  Sys.remove l;
  Sys.remove f;
  [%expect {|
    symlink: failed
    plain open: ok
    |}]

let%expect_test ("O_NOFOLLOW unsupported" [@when quickjs || wasi || win32]) =
  let f = Filename.temp_file "jsoo_nofollow" ".dat" in
  Printf.printf "file: %s\n" (open_nofollow f);
  Sys.remove f;
  [%expect {| file: EINVAL |}]
