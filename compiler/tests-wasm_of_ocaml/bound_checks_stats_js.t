The checks removed by the JavaScript backend in the files of
`bound_checks_stats.t`. Before OCaml 5.0, the checks of array accesses are
only removed when the whole program is known not to use `Obj.truncate`,
which is not the case when a single compilation unit is compiled.

  $ extract () { sed -n "/^  \$ cat > $1 /,/^  > EOF2/p" bound_checks_stats.t | sed -e '1d' -e '$d' -e 's/^  > \{0,1\}//' > $1; }
  $ extract removed.ml
  $ extract kept.ml
  $ ocamlc -c removed.ml kept.ml

The JavaScript backend removes the same checks, except for two of them. In
JavaScript, an integer which is not computed by the generated code (here, a
function parameter) may be any number, so that a fact only bounds it on one
side: the analysis does not track such a bound through a loop whose bound
is a parameter (`bound_below_length`) or through an assignment
(`assigned_index`). Bigarray accesses are only specialized with the
bytecode hints of OCaml 5.6, so that their number depends on the OCaml
version (see `bound_checks_hints.t`).

  $ js_of_ocaml compile --opt 2 --debug stats --debug bound-checks removed.cmo -o removed.js 2>&1 | grep -c ': kept'
  2
  $ js_of_ocaml compile --opt 2 --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks' | sed 's/, [0-9]* bigarrays//'
  Stats - bound checks removed: 73 arrays, 8 strings
  $ js_of_ocaml compile --opt 2 --debug bound-checks kept.cmo -o kept.js 2>&1 | grep -c ': removed'
  0
  [1]
  $ js_of_ocaml compile --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks'
  Stats - bound checks removed: 67 arrays, 8 strings, 0 bigarrays

With effect handlers, the analysis runs on the program after the CPS
transformation. Still, no check of `kept.ml` is removed.

  $ js_of_ocaml compile --opt 2 --effects=cps --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks' | sed 's/, [0-9]* bigarrays//'
  Stats - bound checks removed: 71 arrays, 8 strings
  $ js_of_ocaml compile --opt 2 --effects=cps --debug bound-checks kept.cmo -o kept.js 2>&1 | grep -c ': removed'
  0
  [1]
  $ js_of_ocaml compile --opt 2 --effects=double-translation --debug stats removed.cmo -o removed.js 2>&1 | grep 'bound checks' | sed 's/, [0-9]* bigarrays//'
  Stats - bound checks removed: 73 arrays, 8 strings
  $ js_of_ocaml compile --opt 2 --effects=double-translation --debug bound-checks kept.cmo -o kept.js 2>&1 | grep -c ': removed'
  0
  [1]

An access whose check is removed is compiled to a plain array access.

  $ cat > loop.ml <<'EOF2'
  > let sum a =
  >   let r = ref 0 in
  >   for i = 0 to Array.length a - 1 do
  >     r := !r + a.(i)
  >   done;
  >   !r
  > EOF2
  $ ocamlc -c loop.ml
  $ js_of_ocaml compile --opt 2 --pretty loop.cmo -o loop.js
  $ sed -n '/function(/,/return/p' loop.js
         function(c){
          var d = c.length - 2 | 0, b = 0;
          if(d >= 0){
           var a = 0;
           for(;;){b = b + c[a + 1] | 0; if(d === a) break; a = a + 1 | 0;}
          }
          return b;
  $ js_of_ocaml compile --opt 2 --pretty --disable int-range loop.cmo -o loop.js
  $ sed -n '/function(/,/return/p' loop.js
         function(c){
          var d = c.length - 2 | 0, b = 0;
          if(d >= 0){
           var a = 0;
           for(;;){
            b = b + runtime.caml_check_bound(c, a)[a + 1] | 0;
            if(d === a) break;
            a = a + 1 | 0;
           }
          }
          return b;
