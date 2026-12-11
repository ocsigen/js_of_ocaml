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
  > JS
  $ wasm_of_ocaml --target-env=browser prog.bc -o browser.js
  $ node -r ./fetch.cjs browser.js
  argv: a.out
  cwd: /static
  PATH set: false
  chdir: Error: chdir is only supported on Node.js
  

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
  chdir: Error: chdir is only supported on Node.js
  
