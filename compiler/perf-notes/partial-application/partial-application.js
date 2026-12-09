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

// Partial applications built by caml_call_gen (see README.md). Each
// iteration creates one closure, alternately a plain function and a
// partial application of one of 4 functions missing D arguments, and
// calls it K times through an unknown call site of the generated code.
//
// Variants FORM-dD-K, where FORM is
//   wrapper    the closures of caml_call_gen before #NNNN: for D = 1 or 2,
//              a closure with D parameters which copies the arguments and
//              calls f(...args); otherwise a closure with a rest parameter
//              which goes through caml_call_gen again; l set to D
//   bind       f.bind(null, ...args), l set to D (after #NNNN)
//   bind-nol   f.bind(null, ...args) and no l field anywhere: call sites
//              check f.length
// D is 1 or 3, K is 1, 8 or 32.
//
// On Node.js, with the harness of ../common.js (one process per variant):
//
//   node partial-application.js                      all variants
//   VARIANTS=wrapper-d3-8,bind-d3-8 node partial-application.js
//
// On other JavaScript shells, one variant per run, printing its time in
// ns/iter (the median of 10 rounds):
//
//   sm partial-application.js bind-d3-8           (SpiderMonkey)
//   jsc partial-application.js -- bind-d3-8       (JavaScriptCore)

// runtime/js/stdlib.js, caml_call_gen (effects disabled), before #NNNN
function caml_call_gen_wrapper(f, args) {
  var n = f.l >= 0 ? f.l : (f.l = f.length);
  var argsLen = args.length;
  var d = n - argsLen;
  if (d === 0) return f(...args);
  else if (d < 0) {
    var g = f(...args.slice(0, n));
    if (typeof g !== "function") return g;
    return caml_call_gen_wrapper(g, args.slice(n));
  } else {
    switch (d) {
      case 1: {
        var g = function (x) {
          var nargs = new Array(argsLen + 1);
          for (var i = 0; i < argsLen; i++) nargs[i] = args[i];
          nargs[argsLen] = x;
          return f(...nargs);
        };
        break;
      }
      case 2: {
        var g = function (x, y) {
          var nargs = new Array(argsLen + 2);
          for (var i = 0; i < argsLen; i++) nargs[i] = args[i];
          nargs[argsLen] = x;
          nargs[argsLen + 1] = y;
          return f(...nargs);
        };
        break;
      }
      default: {
        var g = function (...extra_args) {
          if (extra_args.length === 0) extra_args = [undefined];
          return caml_call_gen_wrapper(f, args.concat(extra_args));
        };
      }
    }
    g.l = d;
    return g;
  }
}

// After #NNNN
function caml_call_gen_bind(f, args) {
  var n = f.l >= 0 ? f.l : (f.l = f.length);
  var argsLen = args.length;
  var d = n - argsLen;
  if (d === 0) return f(...args);
  else if (d < 0) {
    var g = f(...args.slice(0, n));
    if (typeof g !== "function") return g;
    return caml_call_gen_bind(g, args.slice(n));
  } else {
    var g = f.bind(null, ...args);
    g.l = d;
    return g;
  }
}

// Without any l field
function caml_call_gen_nol(f, args) {
  var n = f.length;
  var argsLen = args.length;
  var d = n - argsLen;
  if (d === 0) return f(...args);
  else if (d < 0) {
    var g = f(...args.slice(0, n));
    if (typeof g !== "function") return g;
    return caml_call_gen_nol(g, args.slice(n));
  } else return f.bind(null, ...args);
}

const F2 = [(a, x) => a + x, (a, x) => a - x, (a, x) => a ^ x, (a, x) => a | x];
const F4 = [
  (a, x, y, z) => a + x + y + z,
  (a, x, y, z) => a - x + y + z,
  (a, x, y, z) => (a ^ x) + y + z,
  (a, x, y, z) => (a | x) + y + z,
];

function loop(form, D, K) {
  const gen =
    form === "wrapper"
      ? caml_call_gen_wrapper
      : form === "bind"
        ? caml_call_gen_bind
        : caml_call_gen_nol;
  // Call sites of the generated code, for an unknown call
  const arity =
    form === "bind-nol"
      ? (f) => f.length
      : (f) => (f.l >= 0 ? f.l : (f.l = f.length));
  const call =
    D === 1
      ? (f, x) => (arity(f) === 1 ? f(x) : gen(f, [x]))
      : (f, x) => (arity(f) === 3 ? f(x, 1, 2) : gen(f, [x, 1, 2]));
  const make =
    D === 1
      ? (i) =>
          i & 1
            ? gen(F2[(i >> 1) & 3], [i])
            : function (x) {
                return i + x;
              }
      : (i) =>
          i & 1
            ? gen(F4[(i >> 1) & 3], [i])
            : function (x, y, z) {
                return i + x + y + z;
              };
  return (n) => {
    let s = 0;
    for (let i = 0; i < n; i++) {
      const f = make(i);
      for (let j = 0; j < K; j++) s = (s + call(f, j)) | 0;
    }
    return s;
  };
}

const loops = {};
for (const form of ["wrapper", "bind", "bind-nol"])
  for (const D of [1, 3])
    for (const K of [1, 8, 32])
      loops[`${form}-d${D}-${K}`] = { K, make: () => loop(form, D, K) };

function shell(name) {
  const out = typeof print === "function" ? print : console.log;
  const now =
    typeof performance === "object"
      ? () => performance.now()
      : () => Date.now();
  const v = loops[name];
  if (!v) throw new Error(`bad variant ${name}`);
  const run = v.make();
  let iters = 1024;
  for (;;) {
    const t = now();
    run(iters);
    if (now() - t > 50) break;
    iters *= 2;
  }
  const t0 = now();
  while (now() - t0 < 300) run(iters);
  const r = [];
  for (let k = 0; k < 10; k++) {
    const t = now();
    run(iters);
    r.push(((now() - t) * 1e6) / iters);
  }
  r.sort((a, b) => a - b);
  out(`${name} ${((r[4] + r[5]) / 2).toFixed(2)}`);
}

if (typeof require === "function" && typeof module === "object") {
  const { main } = require("../common.js");
  let names;
  if (process.argv[2] !== undefined) names = [process.argv[2]];
  else if (process.env.VARIANTS) names = process.env.VARIANTS.split(",");
  else names = Object.keys(loops);
  main(
    names.map((name) => ({
      name,
      iters: Math.round(1e6 / loops[name].K),
      make: loops[name].make,
    })),
    __filename,
  );
} else {
  const g = globalThis;
  const args = typeof g.scriptArgs === "object" ? g.scriptArgs : g.arguments;
  shell(args[0]?.endsWith(".js") ? args[1] : args[0]);
}
