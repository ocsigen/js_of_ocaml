# Partial applications: `bind` instead of wrapper closures

Part of the [performance notes](../README.md). Benchmark:
[`partial-application.js`](partial-application.js).

## What the runtime does

When a function of arity `n` is called with `m < n` arguments, the call
site's arity check fails and the call goes through `caml_call_gen`
(`runtime/js/stdlib.js`), which builds a partial application missing
`d = n - m` arguments.

Before #NNNN, this partial application was a wrapper closure:

- for `d = 1` or `2`, a closure with `d` parameters, which copies the
  `m` arguments and the new ones into an array and calls `f(...nargs)`;
- otherwise, a closure with a rest parameter, which calls `caml_call_gen`
  again with the concatenated arguments, on every call.

Its `l` field was set to `d`, since the `length` of a closure with a rest
parameter is 0.

Since #NNNN, it is `f.bind(null, ...args)`, with `l` set to `d`. This is
done in the three versions of `caml_call_gen`: without effects, with
`--effects=cps` (the continuation is not bound), and with
`--effects=double-translation`, where the CPS version is bound as well,
`f.cps.bind(null, ...args)`, with `l` set to `d + 1` (CPS call sites
check the arity of the CPS version, see [`cps-arity`](../cps-arity/README.md));
a partial application of a function without CPS version, which cannot
perform an effect, has no CPS version either.

## Engine mechanism

The `length` of a bound function is the `length` of its target minus the
number of bound arguments
([`Function.prototype.bind`](https://tc39.es/ecma262/#sec-function.prototype.bind)),
which is `d` (`d + 1` with `--effects=cps`, whose functions take
the continuation as last argument). So unlike the wrapper closures with a
rest parameter, partial applications no longer need `l` to be correct;
they keep it because reading `length` is slow on V8 (`bind-nol` below).

## Benchmark

`partial-application.js`: each iteration creates one closure, alternately
a plain function and a partial application of one of 4 functions with
`D` arguments missing, and calls it `K` times through the call site of
the generated code (`f.l === D ? f(…) : caml_call_gen(f, […])`). The
variants are `wrapper` (before #NNNN), `bind` (after #NNNN) and
`bind-nol` (`bind`, and no `l` field at all: the call site checks
`f.length`). Times are per iteration: one closure created and called `K`
times.

## Results

```
# partial-application.js  node v26.13.1
wrapper-d1-1        35.39 ns/iter   100%
wrapper-d1-8       123.92 ns/iter   350%
wrapper-d1-32      424.47 ns/iter  1199%
wrapper-d3-1        95.59 ns/iter   270%
wrapper-d3-8       620.79 ns/iter  1754%
wrapper-d3-32     2324.98 ns/iter  6570%
bind-d1-1           23.89 ns/iter    68%
bind-d1-8           89.46 ns/iter   253%
bind-d1-32         254.31 ns/iter   719%
bind-d3-1           25.98 ns/iter    73%
bind-d3-8           92.57 ns/iter   262%
bind-d3-32         286.72 ns/iter   810%
bind-nol-d1-1       28.90 ns/iter    82%
bind-nol-d1-8      146.45 ns/iter   414%
bind-nol-d1-32     505.38 ns/iter  1428%
bind-nol-d3-1       30.34 ns/iter    86%
bind-nol-d3-8      182.84 ns/iter   517%
bind-nol-d3-32     503.86 ns/iter  1424%
```

SpiderMonkey 159.0b5 and JavaScriptCore 324672 (jsvu builds), ns/iter,
median of 3 runs (runs of the same variant differed by up to 30% on
JavaScriptCore):

| variant | SM `K=1` | SM `K=8` | SM `K=32` | JSC `K=1` | JSC `K=8` | JSC `K=32` |
|---|--:|--:|--:|--:|--:|--:|
| wrapper-d1 | 53.3 | 211.5 | 706.6 | 77.4 | 226.2 | 726.0 |
| bind-d1 | 81.1 | 200.0 | 606.7 | 101.3 | 191.4 | 447.2 |
| bind-nol-d1 | 59.5 | 164.1 | 487.7 | 156.2 | 214.6 | 388.2 |
| wrapper-d3 | 76.2 | 394.6 | 1490.7 | 115.9 | 431.8 | 1373.1 |
| bind-d3 | 85.1 | 220.7 | 661.4 | 115.2 | 203.9 | 474.5 |
| bind-nol-d3 | 69.3 | 174.4 | 533.6 | 149.5 | 251.4 | 508.4 |

- With `D = 3`, the wrapper goes through `caml_call_gen` on every call:
  with `bind`, 32 calls are 8.1× faster on V8, 2.3× on SpiderMonkey and
  2.9× on JavaScriptCore; 8 calls, 6.7×, 1.8× and 2.1×.
- With `D = 1`, `bind` is faster once the partial application is called
  8 times or more: 1.4× to 1.7× on V8, 1.2× to 1.6× on JavaScriptCore,
  5% to 16% on SpiderMonkey.
- A partial application called once is cheaper with `bind` on V8 (by a
  third, and 3.7× with `D = 3`), but more expensive on SpiderMonkey (+52%
  with `D = 1`, +12% with `D = 3`) and on JavaScriptCore (+31% with
  `D = 1`, equal with `D = 3`).
- Without `l` (`bind-nol`), V8 is 1.6× to 2× slower than with `l` once
  the partial application is called several times, since it reads
  `length` through an accessor; SpiderMonkey is about 20% faster.

How often real programs build partial applications at run time was not
measured: partial applications of known functions are compiled to
closures, so `caml_call_gen` only builds them for unknown functions.

## Semantics

The generated code only calls a partial application directly with
exactly `d` arguments; otherwise it goes through `caml_call_gen`. A
JavaScript caller passing a different number of arguments now gets the
behaviour of an ordinary OCaml function (missing arguments are
`undefined`, extra ones are ignored), whereas the wrapper with a rest
parameter used to apply the extra arguments, or to build another partial
application when called with too few. Such calls were never supported for
other OCaml functions.

## Verdict

**Validated** on V8 and JavaScriptCore: `bind` is faster as soon as the
partial application is called several times, by up to 8× on V8 when more
than 2 arguments are missing. On SpiderMonkey, it is faster from 8 calls,
by 2.3× at 32 calls when 3 arguments are missing, and slower for a
partial application called once. Changed in #NNNN.
