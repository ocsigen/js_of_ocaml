# Arity checks on closure pairs (double translation)

Part of the [performance notes](../README.md). Benchmark:
[`cps-arity.js`](cps-arity.js).

## What the compiler does

With `--effects=double-translation`, a function that may perform an
effect is a pair: its direct-style version `f`, whose `cps` field is its
CPS version, which takes the continuation as an extra argument. The pair
is built by `caml_cps_closure` (`runtime/js/effect.js`), which only sets
`f.cps`. Like any function, each version gets its `l` field (the arity
cache, since reading `length` is slow on V8) at its first call through an
arity check.

An unknown call in CPS code (`compiler/lib/generate.ml`,
`apply_fun_raw`) checks the arity of the CPS version when there is one,
of the direct-style version otherwise:

```js
var c = f.cps;
c ? (c.l === m + 1 ? c(a1, …, am, k) : caml_call_gen_cps(f, [a1, …, am, k]))
  : (f.l === m ? k(f(a1, …, am)) : caml_call_gen_cps(f, [a1, …, am, k]))
```

Code only switches to CPS versions under an effect handler, so most CPS
versions are never called.

## Alternatives measured

- **cps-single**: since the CPS version always takes exactly one more
  argument, check the direct-style version only,
  `f.l === m ? (c ? c(a1, …, am, k) : k(f(a1, …, am))) : caml_call_gen_cps(…)`,
  with `caml_cps_closure` setting `f.l = f.length`. The `l` field of CPS
  versions is then never read nor set, and the call is smaller.
- **cps-eager**: keep the two checks, and set `l` on both versions when
  the pair is created.
- **direct-length**, **direct-const**: `caml_cps_closure` sets `f.l`,
  from `f.length` or from an arity given by the compiler, so that pairs
  have a single shape `{ l, cps }` instead of `{ cps }` then
  `{ cps, l }`.

## Benchmark

`cps-arity.js`: each iteration creates one closure, alternately a plain
function and a pair, and calls it `K` times through a CPS call site
(`cps-*`) or a direct-style call site (`direct-*`). Times are per
iteration: one closure created and called `K` times. The `create-*`
variants only create pairs (stored in an array, so that they escape),
since most pairs are never called in CPS.

## Results

```
# cps-arity.js  node v26.13.1
cps-today-1           23.38 ns/iter   100%
cps-today-8           51.83 ns/iter   222%
cps-today-32         142.93 ns/iter   611%
cps-eager-1           21.81 ns/iter    93%
cps-eager-8           49.04 ns/iter   210%
cps-eager-32         134.14 ns/iter   574%
cps-single-1          24.07 ns/iter   103%
cps-single-8          54.13 ns/iter   231%
cps-single-32        146.20 ns/iter   625%
direct-lazy-1         25.47 ns/iter   109%
direct-lazy-8         45.11 ns/iter   193%
direct-lazy-32        95.42 ns/iter   408%
direct-length-1       24.23 ns/iter   104%
direct-length-8       50.90 ns/iter   218%
direct-length-32     102.27 ns/iter   437%
direct-const-1        20.91 ns/iter    89%
direct-const-8        45.44 ns/iter   194%
direct-const-32       92.49 ns/iter   396%
# cps-arity.js  node v26.13.1   (load average 7 to 8)
create-lazy        37.86 ns/iter   100%
create-length      44.33 ns/iter   117%
create-const       43.65 ns/iter   115%
create-eager       50.50 ns/iter   133%
```

SpiderMonkey 159.0b5 and JavaScriptCore 324672 (jsvu builds), ns/iter,
median of 3 runs:

| variant | SM `K=1` | SM `K=8` | SM `K=32` | JSC `K=1` | JSC `K=8` | JSC `K=32` |
|---|--:|--:|--:|--:|--:|--:|
| cps-today | 33.7 | 167.0 | 538.7 | 99.6 | 139.8 | 216.0 |
| cps-eager | 34.3 | 144.8 | 503.6 | 60.1 | 90.8 | 160.3 |
| cps-single | 38.4 | 172.3 | 638.9 | 97.0 | 126.6 | 215.3 |
| direct-lazy | 29.0 | 96.8 | 298.6 | 102.8 | 130.3 | 179.7 |
| direct-length | 28.8 | 100.8 | 370.7 | 96.6 | 113.6 | 167.0 |
| direct-const | 31.7 | 100.6 | 340.5 | 57.9 | 81.0 | 134.5 |

Creating pairs only, median of 3 runs, with the machine loaded (load
average 7 to 8; runs of the same variant differed by up to 2×):

| variant | SM | JSC |
|---|--:|--:|
| create-lazy | 51.1 | 20.8 |
| create-length | 63.4 | 130.0 |
| create-const | 44.2 | 23.6 |
| create-eager | 78.7 | 27.7 |

- **cps-single** is no faster: within 5% of the current code on V8 and
  on JavaScriptCore (9% faster at `K=8`), and 3% to 19% slower on
  SpiderMonkey.
- **cps-eager** is faster when CPS versions are called (5% to 7% on V8,
  up to 13% on SpiderMonkey, 26% to 40% on JavaScriptCore), but creating
  a pair costs 33% more on V8, since `l` is the first property added to
  the CPS version. Most pairs are never called in CPS.
- Setting `f.l` in `caml_cps_closure` makes creating a pair 15% to 17%
  more expensive on V8. From `f.length` (**direct-length**), it is also
  slower to call on V8 from `K=8` (7% to 13%) and on SpiderMonkey at
  `K=32` (24%), and reading `length` on a freshly created function is
  very slow on JavaScriptCore (`create-length`). With an arity given by
  the compiler (**direct-const**), calls are 25% to 44% faster on
  JavaScriptCore, but up to 14% slower on SpiderMonkey.

No real program was measured.

## Verdict

**Not validated** for the alternatives: none is consistently faster
across engines, and those which set `l` at creation make every pair more
expensive to create, while most CPS versions are never called. The
current code is kept: `caml_cps_closure` only sets `cps`, and CPS call
sites check the arity of the CPS version.
