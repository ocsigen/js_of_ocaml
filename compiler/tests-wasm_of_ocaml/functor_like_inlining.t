A function which only builds a value, such as a derived serializer, looks
functor-like to the inliner: no loop, mostly allocations, and it returns a
block. Functor-like functions are inlined at every call site, so at -O2 and
-O3 those used more than once must still be smaller than
[functor-inlining-limit], or a large serializer used in many places gets
copied into each of them.

Generate a serializer for a variant with 200 constructors, called three times.

  $ { echo 'type sexp = Atom of string | List of sexp list'
  >   printf 'type t ='
  >   for i in $(seq 200); do printf ' | C%d of int' $i; done
  >   echo
  >   echo 'let sexp_of_t = function'
  >   for i in $(seq 200); do
  >     echo "  | C$i x -> List [ Atom \"C$i\"; Atom (string_of_int x);"
  >     echo "      Atom (string_of_int (x + 1)) ]"
  >   done
  >   echo 'let rec print = function'
  >   echo '  | Atom s -> print_string s'
  >   echo '  | List l -> List.iter print l'
  >   echo 'let () ='
  >   echo '  print (sexp_of_t (C1 1));'
  >   echo '  print (sexp_of_t (C2 2));'
  >   echo '  print (sexp_of_t (C3 3))'
  > } > serializer.ml
  $ ocamlc -g serializer.ml -o serializer.bc

Print whether the inliner considers any function with a body larger than 2000
functor-like.

  $ large_functor_like () {
  >   awk '/ <- / && /functor:true/ {
  >          split($0, a, " size:"); split(a[2], b, "/");
  >          if (b[1] + 0 > 2000) n++ }
  >        END { print (n > 0 ? "some" : "none") }'
  > }

Without the limit, the serializer is functor-like.

  $ wasm_of_ocaml --opt 3 --debug inlining --set functor-inlining-limit=1000000 \
  >   serializer.bc -o unlimited.js 2>&1 | large_functor_like
  some

With the default limit, it is not.

  $ wasm_of_ocaml --opt 3 --debug inlining serializer.bc -o limited.js 2>&1 \
  >   | large_functor_like
  none

The program still runs.

  $ node limited.js
  C112C223C334
