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

// Arity checks on closure pairs with --effects=double-translation (see
// README.md). Each iteration creates one closure, alternately a plain
// function and a (direct-style, CPS) pair built like caml_cps_closure
// does, and calls it K times through an unknown call site of the
// generated code.
//
// Variants SITE-K, at a CPS call site, where SITE is
//   cps-today    pair { cps }; the call site checks f.cps.l, or f.l when
//                there is no CPS version (what js_of_ocaml does)
//   cps-eager    same call site; l also set on both versions at creation
//   cps-single   pair { l, cps } with l = f.length; the call site checks
//                f.l only, since the CPS version takes one more argument
// and, at a direct-style call site (f.l === 1 ? f(x) : ...):
//   direct-lazy    pair { cps }; l set at the first call (what
//                  js_of_ocaml does)
//   direct-length  caml_cps_closure sets f.l = f.length
//   direct-const   caml_cps_closure sets f.l to an arity given by the
//                  compiler
// K is 1, 8 or 32. Variants create-PAIR only create pairs, where PAIR is
//   lazy     { cps } (what js_of_ocaml does)
//   length   { l, cps }, l = f.length
//   const    { l, cps }, l given by the compiler
//   eager    { l, cps }, and l set on the CPS version as well
// since most CPS versions are never called.
//
// On Node.js, with the harness of ../common.js (one process per variant):
//
//   node cps-arity.js                      all variants
//   VARIANTS=cps-today-8,cps-single-8 node cps-arity.js
//
// On other JavaScript shells, one variant per run, printing its time in
// ns/iter (the median of 10 rounds):
//
//   sm cps-arity.js cps-single-8           (SpiderMonkey)
//   jsc cps-arity.js -- cps-single-8       (JavaScriptCore)

function k0(x) {
  return x;
}
function cps_f(x, k) {
  return k(x);
}

// Closure pairs, as built by caml_cps_closure
const pairs = {
  lazy: (f, g) => {
    f.cps = g;
    return f;
  },
  length: (f, g) => {
    f.l = f.length;
    f.cps = g;
    return f;
  },
  const: (f, g) => {
    f.l = 1;
    f.cps = g;
    return f;
  },
  eager: (f, g) => {
    f.l = 1;
    f.cps = g;
    g.l = 2;
    return f;
  },
};

// Call sites of the generated code, for an unknown call with 1 argument
// (CPS: and a continuation). The fallback (caml_call_gen) is never taken.
function cps_two_checks(f, x, k) {
  const c = f.cps;
  return c
    ? (c.l >= 0 ? c.l : (c.l = c.length)) === 2
      ? c(x, k)
      : 0
    : (f.l >= 0 ? f.l : (f.l = f.length)) === 1
      ? k(f(x))
      : 0;
}
function cps_one_check(f, x, k) {
  const c = f.cps;
  return (f.l >= 0 ? f.l : (f.l = f.length)) === 1
    ? c
      ? c(x, k)
      : k(f(x))
    : 0;
}
function direct(f, x) {
  return (f.l >= 0 ? f.l : (f.l = f.length)) === 1 ? f(x) : 0;
}

function loop(pair, call, K) {
  function make(i) {
    const f = function (x) {
      return x + i;
    };
    return i & 1
      ? pair(f, function (x, k) {
          return k(x + i);
        })
      : f;
  }
  return (n) => {
    let s = 0;
    for (let i = 0; i < n; i++) {
      const f = make(i);
      for (let j = 0; j < K; j++) s = (s + call(f, j, k0)) | 0;
    }
    return s;
  };
}

const sites = {
  "cps-today": [pairs.lazy, cps_two_checks],
  "cps-eager": [pairs.eager, cps_two_checks],
  "cps-single": [pairs.length, cps_one_check],
  "direct-lazy": [pairs.lazy, direct],
  "direct-length": [pairs.length, direct],
  "direct-const": [pairs.const, direct],
};
const loops = {};
for (const site of Object.keys(sites))
  for (const K of [1, 8, 32])
    loops[`${site}-${K}`] = { K, make: () => loop(...sites[site], K) };

// The pairs are stored in an array, so that they escape, as in a program
const sink = new Array(256).fill(null);
function create(pair) {
  return (n) => {
    let s = 0;
    for (let i = 0; i < n; i++) {
      const f = pair(
        function (x) {
          return x + i;
        },
        function (x, k) {
          return k(x + i);
        },
      );
      sink[i & 255] = f;
      s = (s + i) | 0;
    }
    return s;
  };
}
for (const pair of Object.keys(pairs))
  loops[`create-${pair}`] = { K: 1, make: () => create(pairs[pair]) };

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
      iters: Math.round(2e6 / loops[name].K),
      make: loops[name].make,
    })),
    __filename,
  );
} else {
  const g = globalThis;
  const args = typeof g.scriptArgs === "object" ? g.scriptArgs : g.arguments;
  shell(args[0]?.endsWith(".js") ? args[1] : args[0]);
}
