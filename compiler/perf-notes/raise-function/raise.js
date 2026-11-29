// Js_of_ocaml
// http://www.ocsigen.org/js_of_ocaml/
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU Lesser General Public License as published by
// the Free Software Foundation, with linking exception;
// either version 2.1 of the License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Lesser General Public License for more details.
//
// You should have received a copy of the GNU Lesser General Public License
// along with this program; if not, write to the Free Software
// Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.

"use strict";

// Cost of raising an OCaml exception, depending on where the [throw] is.
// js_of_ocaml used to compile [raise e] to an inline
// [throw caml_maybe_attach_backtrace(e, 1)]. It now calls a small runtime
// function which performs the throw (see README.md and generate.ml,
// [throw_statement]).
//
// The function under test is a lookup in an association list, as
// [List.assoc], which fails with [Not_found]; the exception is caught by
// the caller. A variant is FORM-SIZE, where SIZE is the number of
// statements added to the loop body, to make the function larger (0, 20 or
// 150), and FORM is
//   head       for(;;){if(! l) throw Not_found; ...}
//   after      while(l){...} throw Not_found;
//   function   while(l){...} caml_raise_exn(Not_found);
//              where caml_raise_exn performs the throw
//
// The only-* variants are about a function which does nothing but raise,
// as [failwith]:
//   only-inline     function failwith(s){throw [0, Failure, s];}
//   only-function   function failwith(s){caml_raise_exn_with_arg(Failure, s);}
//
//   node raise.js                 all variants
//   node raise.js function-150    one variant, as JSON

const { main } = require("../common.js");

const Not_found = [248, "Not_found", -6];

function caml_maybe_attach_backtrace(exn, _force) {
  return exn;
}

function caml_raise_exn(exn) {
  throw caml_maybe_attach_backtrace(exn, 1);
}

// Tests which never succeed: they only make the function larger
function padding(size) {
  let s = "";
  for (let i = 0; i < size; i++)
    s += `if(k === ${1000 + i}) x = x + b[1] + ${i} | 0;\n`;
  return s;
}

const forms = {
  head: (pad) => `
    var x = 0;
    for(;;){
      if(! l) throw caml_maybe_attach_backtrace(Not_found, 1);
      var b = l[1], l = l[2];
      if(b[1] === k) return b[2] + x | 0;
      ${pad}
    }`,
  after: (pad) => `
    var x = 0;
    while(l){
      var b = l[1], l = l[2];
      if(b[1] === k) return b[2] + x | 0;
      ${pad}
    }
    throw caml_maybe_attach_backtrace(Not_found, 1);`,
  function: (pad) => `
    var x = 0;
    while(l){
      var b = l[1], l = l[2];
      if(b[1] === k) return b[2] + x | 0;
      ${pad}
    }
    caml_raise_exn(Not_found);`,
};

function make(form, size) {
  return () => {
    const assoc = new Function(
      "caml_maybe_attach_backtrace",
      "caml_raise_exn",
      "Not_found",
      `"use strict"; return function assoc(k, l){${forms[form](padding(size))}}`,
    )(caml_maybe_attach_backtrace, caml_raise_exn, Not_found);
    let l = 0;
    for (let i = 0; i < 5; i++) l = [0, [0, i, i], l];
    return (n) => {
      let acc = 0;
      for (let i = 0; i < n; i++) {
        try {
          acc = (acc + assoc(-1, l)) | 0;
        } catch (e) {
          if (e !== Not_found) throw e;
          acc = (acc + 1) | 0;
        }
      }
      return acc;
    };
  };
}

const Failure = [248, "Failure", -3];

function caml_raise_exn_with_arg(tag, arg) {
  throw caml_maybe_attach_backtrace([0, tag, arg], 1);
}

function make_only(inline) {
  return () => {
    const failwith = inline
      ? (s) => {
          throw caml_maybe_attach_backtrace([0, Failure, s], 1);
        }
      : (s) => {
          caml_raise_exn_with_arg(Failure, s);
        };
    return (n) => {
      let acc = 0;
      for (let i = 0; i < n; i++) {
        try {
          failwith("x");
        } catch (e) {
          if (e[1] !== Failure) throw e;
          acc = (acc + e[2].length) | 0;
        }
      }
      return acc;
    };
  };
}

const variants = [];
for (const size of [0, 20, 150])
  for (const form of ["head", "after", "function"])
    variants.push({
      name: `${form}-${size}`,
      iters: 5e4,
      make: make(form, size),
    });

variants.push({ name: "only-inline", iters: 5e4, make: make_only(true) });
variants.push({ name: "only-function", iters: 5e4, make: make_only(false) });

main(variants, __filename);
