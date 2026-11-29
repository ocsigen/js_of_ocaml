# Raising exceptions from a runtime function

Part of the [performance notes](../README.md). Benchmark: [`raise.js`](raise.js).

## What the compiler does

`raise e` used to be compiled to an inline `throw`
(`compiler/lib/generate.ml`, `throw_statement`):

```js
throw caml_maybe_attach_backtrace(e, 1);
```

Since #2539, the exception is thrown by a small runtime function
(`runtime/js/fail.js`), which the generated code calls:

```js
caml_raise_exn(e);
```

where

```js
function caml_raise_exn(exn) {
  throw caml_maybe_attach_backtrace(exn, 1);
}
```

There is one such function for each kind of raise: `caml_raise_exn`,
`caml_reraise_exn` (re-raise, which keeps the backtrace),
`caml_raise_exn_notrace` (`raise_notrace`) and `caml_raise_exn_with_arg`
(`raise (E arg)`, which also builds the exception).

A function which does nothing but raise an exception, such as `failwith`
(its code is a single block), keeps an inline `throw`: see below.

## V8 mechanism

For each exception thrown, V8 computes the source location of the `throw`
(`Isolate::Throw` calls `Isolate::ComputeLocation`), even when the value
thrown is not an `Error` and the exception is caught right away. This
happens for code run from the top level of a Node.js script. #2582
measured this computation at 41% of the run time of ocamlc.

The cost of this computation depends on the function containing the
`throw`. In `perf` profiles of ocamlc and of the benchmark below, the time
that varies is spent in `SourcePositionTableIterator::Advance`, which
scans the table of source positions of the function, and it grows with
the amount of code that precedes the `throw` in the function. When the `throw` is in a function of
its own, this function is tiny and there is nothing to scan, wherever the
call to it is located.

We have not looked for the reason why the runtime function is also faster
than an inline `throw` at the very start of a small function.

## Benchmark

`raise.js`: a lookup in an association list of 5 elements, as
`List.assoc`, which fails with `Not_found`; the exception is caught by the
caller. The `throw` is either at the head of the loop (`head`), after the
loop (`after`), or in a runtime function called after the loop
(`function`). The number is the count of statements added to the loop body
to make the function larger: each is a test which is evaluated but never
succeeds.

The two `only-*` variants are about a function which does nothing but
raise, as `failwith`: it either contains the `throw` (`only-inline`) or
calls the runtime function (`only-function`).

## Results

```
# raise.js  node v25.8.2
head-0           1066.11 ns/iter   100%
after-0          1196.62 ns/iter   112%
function-0        451.76 ns/iter    42%
head-20           867.45 ns/iter    81%
after-20         1700.07 ns/iter   159%
function-20       552.08 ns/iter    52%
head-150         1049.02 ns/iter    98%
after-150        6716.79 ns/iter   630%
function-150      757.02 ns/iter    71%
only-inline       649.27 ns/iter    61%
only-function     725.33 ns/iter    68%
# raise.js  node v26.0.0
head-0           1113.70 ns/iter   100%
after-0          1220.20 ns/iter   110%
function-0        465.15 ns/iter    42%
head-20           957.90 ns/iter    86%
after-20         1799.66 ns/iter   162%
function-20       544.07 ns/iter    49%
head-150         1192.34 ns/iter   107%
after-150        6918.60 ns/iter   621%
function-150     1029.04 ns/iter    92%
only-inline       720.24 ns/iter    65%
only-function     851.09 ns/iter    76%
# raise.js  node v24.0.0-v8-canary2025030537242e55ac
head-0           1166.80 ns/iter   100%
after-0          1120.41 ns/iter    96%
function-0        456.22 ns/iter    39%
head-20           886.37 ns/iter    76%
after-20         1751.94 ns/iter   150%
function-20       549.01 ns/iter    47%
head-150         1086.35 ns/iter    93%
after-150        6857.55 ns/iter   588%
function-150      772.92 ns/iter    66%
only-inline       559.88 ns/iter    48%
only-function     611.23 ns/iter    52%
# raise.js  node v25.8.2  --no-turbofan --no-maglev --no-sparkplug
head-0            691.14 ns/iter   100%
after-0           778.14 ns/iter   113%
function-0        775.19 ns/iter   112%
head-20          1133.17 ns/iter   164%
after-20         1974.59 ns/iter   286%
function-20      1166.36 ns/iter   169%
head-150         3851.78 ns/iter   557%
after-150        9731.99 ns/iter  1408%
function-150     3994.00 ns/iter   578%
only-inline       750.06 ns/iter   109%
only-function     804.05 ns/iter   116%
```

A raise from the runtime function costs about half as much as an inline
`throw` in a small function, and its cost barely depends on the size of
the function. The cost of an inline `throw` located after the loop grows
with the size of the loop: with 150 additional statements, it is five to
seven times more expensive than a `throw` at the head of the loop, and
about nine times more expensive than the runtime function. In the
interpreter (last table), the runtime function costs about the same as a
`throw` at the head of the loop, and a `throw` after the loop is still the
most expensive; there, the additional statements also make the loop itself
slower.

When the function does nothing but raise, it is already a small dedicated
function, and calling the runtime function from it only adds a call: this
is 7% to 18% slower than the inline `throw`. Hence the exception made for
these functions.

## Real program

`ocamlc.byte` (OCaml 5.5) compiled with `--opt 2 --pretty`, compiling
`benchmarks/sources/ml/*.ml` (20 files), as in
`benchmarks/benchmark-ocamlc`. Instructions are counted with `perf stat`
on two passes over the sources, with `--single-threaded` so that the count
is reproducible; wall-clock times are for four passes with the default
flags (three runs each).

| | inline `throw` (master) | runtime function | |
|---|---|---|---|
| instructions, node 24 canary (V8 13.6) | 39.97e9 | 33.06e9 | −17% |
| instructions, node 25.8.2 (V8 14.1) | 45.16e9 | 33.27e9 | −26% |
| time, node 24 canary (V8 13.6) | 9.21–10.15 s | 7.24–7.56 s | −22% |
| time, node 25.8.2 (V8 14.1) | 9.03–9.83 s | 6.96–8.07 s | −21% |

The node 24 canary is the one used by the continuous benchmarks
(`bench.Dockerfile`).

`benchmarks/sources/ml/kb.ml`, compiled with `--opt 2`, raises most of its
exceptions through `failwith`. Instructions, counted in the same way:

| | inline `throw` (master) | runtime function everywhere | runtime function, except in functions which only raise |
|---|---|---|---|
| node 24 canary (V8 13.6) | 143.2e9 | 154.3e9 (+8%) | 142.2e9 (−1%) |
| node 25.8.2 (V8 14.1) | 142.6e9 | 153.7e9 (+8%) | 140.6e9 (−1%) |

The generated code is also slightly smaller:

| minified, bytes | inline `throw` (master) | runtime function | gzip -9 |
|---|---|---|---|
| `stdlib.cma` | 321,846 | 320,127 | −73 |
| `js_of_ocaml.bc` | 3,551,330 | 3,544,656 | −288 |

## Verdict

**Validated** on V8. Not measured on SpiderMonkey and JavaScriptCore.
