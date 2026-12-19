With --target-env, the loader does not detect the environment.

  $ cat > prog.ml <<'ML'
  > let () =
  >   Printf.printf "argv: %s\n" (Filename.basename Sys.argv.(0));
  >   Printf.printf "cwd: %s\n" (if Sys.getcwd () = "/static" then "/static" else "real");
  >   Printf.printf "PATH set: %b\n" (Sys.getenv_opt "PATH" <> None);
  >   (try Sys.chdir "/" with Sys_error msg -> Printf.printf "chdir: %s\n" msg);
  >   exit 3
  > ML
  $ ocamlc prog.ml -o prog.bc

nodejs: the Node.js code is used.

  $ wasm_of_ocaml --target-env=nodejs prog.bc -o nodejs.js
  $ node nodejs.js
  argv: nodejs.js
  cwd: real
  PATH set: true
  [3]

browser: no Node.js code is used, even when running on Node.js. The code is
fetched (here, with a fetch function reading files) rather than read with
node:fs, there is no access to the environment or the file system, and exit
does not stop the program. The output goes through console.log, which adds a
newline.

  $ cat > fetch.cjs <<'JS'
  > globalThis.fetch = async (url) =>
  >   new Response(require("node:fs").readFileSync(url), {
  >     headers: { "content-type": "application/wasm" },
  >   });
  > // With bun, a pending compilation does not keep the process alive
  > const instantiateStreaming = WebAssembly.instantiateStreaming;
  > WebAssembly.instantiateStreaming = (...args) => {
  >   const timer = setInterval(() => {}, 1000);
  >   return instantiateStreaming(...args).finally(() => clearInterval(timer));
  > };
  > JS
  $ wasm_of_ocaml --target-env=browser prog.bc -o browser.js
  $ node -r ./fetch.cjs browser.js
  argv: a.out
  cwd: /static
  PATH set: false
  

Temporary files can be created in the in-memory file system.

  $ cat > temp.ml <<'ML'
  > let () =
  >   let name = Filename.temp_file "a" ".txt" in
  >   print_string (Filename.dirname name)
  > ML
  $ ocamlc temp.ml -o temp.bc
  $ wasm_of_ocaml --target-env=browser temp.bc -o temp.js
  $ node -r ./fetch.cjs temp.js
  /tmp

Only the standard output and error are written to the console.

  $ cat > closed.ml <<'ML'
  > let () =
  >   let fd = Unix.openfile "/static/f" [ O_WRONLY; O_CREAT ] 0o644 in
  >   Unix.close fd;
  >   match Unix.write_substring fd "lost" 0 4 with
  >   | _ -> print_string "written"
  >   | exception Unix.Unix_error (EBADF, _, _) -> print_string "EBADF"
  > ML
  $ ocamlc -I +unix unix.cma closed.ml -o closed.bc
  $ wasm_of_ocaml -q --target-env=browser closed.bc -o closed.js
  $ node -r ./fetch.cjs closed.js
  EBADF

The target environment is part of the build configuration, left out when it
is the default.

  $ wasm_of_ocaml --effects=disabled --build-config
  effects=disabled
  $ wasm_of_ocaml --effects=disabled --target-env=browser --build-config
  effects=disabled+target-env=browser

An explicit --target-env is kept when the applied configuration does not set
one (dune builds the runtime with the configuration of the executable and the
options of build_runtime_flags), and must agree with it otherwise.

  $ wasm_of_ocaml --target-env=browser --apply-build-config effects=disabled --build-config
  effects=disabled+target-env=browser
  $ wasm_of_ocaml --apply-build-config effects=disabled+target-env=nodejs --build-config
  effects=disabled+target-env=nodejs
  $ wasm_of_ocaml --target-env=browser --apply-build-config effects=disabled+target-env=nodejs --build-config 2>&1 | sed 's/^.*Error/Error/'
  Error: --target-env=browser conflicts with the build configuration (target-env=nodejs)

Separate compilation: the linker takes the target environment from the
runtime. The compiled units do not depend on it.

  $ wasm_of_ocaml build-runtime --target-env=browser -o runtime.wasma
  $ wasm_of_ocaml compile "$(ocamlc -where | tr -d '\r')/stdlib.cma" -o stdlib.wasma
  $ wasm_of_ocaml compile "$(ocamlc -where | tr -d '\r')/std_exit.cmo" -o std_exit.wasmo
  $ wasm_of_ocaml compile prog.cmo -o prog.wasmo
  $ wasm_of_ocaml link runtime.wasma stdlib.wasma prog.wasmo std_exit.wasmo -o separate.js
  $ node -r ./fetch.cjs separate.js
  argv: a.out
  cwd: /static
  PATH set: false
  

The name of the module starting the program depends on how the pseudo
filesystem is set up, so that a browser does not use a stale one.

  $ echo data > data.txt
  $ link () { wasm_of_ocaml link "$@" runtime.wasma stdlib.wasma prog.wasmo std_exit.wasmo; }
  $ link -o fs1.js
  $ link --no-extern-fs -o fs2.js
  $ link --no-extern-fs --file data.txt -o fs3.js
  $ echo other > data.txt
  $ link --no-extern-fs --file data.txt -o fs4.js
  $ ls fs1.assets fs2.assets fs3.assets fs4.assets | grep start- | sort -u | wc -l | tr -d ' '
  4

The embedded files are part of the Wasm code. The last one is used when
several files have the same name.

  $ cat > read.ml <<'ML'
  > let () =
  >   let ic = open_in_bin "/static/binary" in
  >   let s = really_input_string ic (in_channel_length ic) in
  >   let expected = String.init 1024 (fun i -> Char.chr (i land 255)) in
  >   Printf.printf "%b %s" (String.equal s expected) (String.concat " " (Array.to_list (Sys.readdir "/static")))
  > ML
  $ cat > gen.ml <<'ML'
  > let () =
  >   set_binary_mode_out stdout true;
  >   for i = 0 to 1023 do print_char (Char.chr (i land 255)) done
  > ML
  $ ocaml gen.ml > binary
  $ ocamlc read.ml -o read.bc
  $ FILES="--file data.txt:/static/binary --file binary"
  $ wasm_of_ocaml --target-env=browser --no-extern-fs $FILES read.bc -o whole.js
  $ node -r ./fetch.cjs whole.js
  true binary
  $ wasm_of_ocaml compile read.cmo -o read.wasmo
  $ wasm_of_ocaml link --no-extern-fs $FILES runtime.wasma stdlib.wasma read.wasmo std_exit.wasmo -o separate.js
  $ node -r ./fetch.cjs separate.js
  true binary

When running under Node.js, they must be in an in-memory directory.

  $ wasm_of_ocaml --file data.txt:/data/data.txt read.bc -o error.js
  $ node error.js 2>&1 | grep -o "/data/data.txt: cannot register file"
  /data/data.txt: cannot register file
