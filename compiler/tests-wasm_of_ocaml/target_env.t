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
  

The runtime of separate compilation can be built for a target environment too.

  $ wasm_of_ocaml build-runtime --target-env=browser -o runtime.wasma
