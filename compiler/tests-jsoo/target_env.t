The target environment is part of the build configuration, left out when it
is the default.

  $ js_of_ocaml --effects=disabled --build-config
  effects=disabled
  $ js_of_ocaml --effects=disabled --target-env=browser --build-config
  effects=disabled+target-env=browser

An explicit --target-env is kept when the applied configuration does not set
one: dune builds the runtime with the configuration of the executable and the
options of build_runtime_flags.

  $ js_of_ocaml --target-env=browser --apply-build-config effects=disabled --build-config
  effects=disabled+target-env=browser

Separate compilation: the compiled units do not depend on the target
environment, so they need not be compiled with the one of the runtime.

  $ cat > prog.ml <<'ML'
  > let () = print_endline (if Sys.getcwd () = "/static/" then "browser" else "nodejs")
  > ML
  $ ocamlc -c prog.ml
  $ js_of_ocaml build-runtime --target-env=browser -o runtime.js
  $ js_of_ocaml compile "$(ocamlc -where | tr -d '\r')/stdlib.cma" -o stdlib.cma.js
  $ js_of_ocaml compile "$(ocamlc -where | tr -d '\r')/std_exit.cmo" -o std_exit.js
  $ js_of_ocaml compile prog.cmo -o prog.js
  $ js_of_ocaml link runtime.js stdlib.cma.js prog.js std_exit.js -o separate.js
  $ node separate.js
  browser
