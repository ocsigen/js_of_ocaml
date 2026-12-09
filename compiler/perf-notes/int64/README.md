# Representation of `Int64.t`

Part of the [performance notes](../README.md). Benchmark:
[`int64.js`](int64.js).

```
node compiler/perf-notes/int64/int64.js
VARIANTS=sha512-own,sha512-two node compiler/perf-notes/int64/int64.js
d8 compiler/perf-notes/int64/int64.js -- sha512-two
node compiler/perf-notes/int64/int64.js check
```

## What the runtime does

An `int64` is an object of class `MlInt64` (`runtime/js/int64.js`) with
three fields: `lo` (bits 0 to 23), `mi` (bits 24 to 47) and `hi` (bits 48
to 63), each a non-negative integer. Every operation allocates a new
object. Multiplication works on these 24-bit limbs with float arithmetic,
whose products are exact below 2^53. The generated code creates the
constants with `caml_int64_create_lo_mi_hi(lo, mi, hi)`
(`compiler/lib/generate.ml`). The three fields are also read in
`runtime/js/mlBytes.js` (64-bit reads and writes on bytes) and
`runtime/js/ieee_754.js` (`Int64.bits_of_float`), and the JSON encoding of
`lib/js_of_ocaml/json.ml` writes an int64 as `[255, lo, mi, hi]`. Base's
JavaScript runtime calls `caml_int64_create_lo_mi_hi`.

The polymorphic operations (`compare`, `Hashtbl.hash`, `Marshal`,
`Obj.tag`) recognize a custom block by its field `caml_custom`, which
names its operations in `caml_custom_ops`. Until #2690, the constructor of
`MlInt64` stored `caml_custom = "_j"` in each value. Since #2690, the
field is on the prototype:

```js
MlInt64.prototype.caml_custom = "_j";
```

The runtime reads it as `v.caml_custom` or `v?.caml_custom`, which finds
it on the prototype, and `Obj.dup` copies an int64 with its `slice`
method, which keeps the class.

The same change was made, without measurements, for the other two
classes of custom blocks, `Ml_Bigarray` (`runtime/js/bigarray.js`) and
`MlNat` (`runtime/js/nat.js`).

Two other representations were measured:

- **Two fields**, the low and the high 32 bits as signed 32-bit integers
  (`lo | 0`, `hi | 0`). Addition detects the carry with an unsigned
  comparison of the low words; multiplication computes the high word of
  the product of the low words on 16-bit halves (as `caml_lxm_umulh` in
  `runtime/js/prng.js`) and the cross products with `Math.imul`; division
  works 16 bits at a time when the divisor is below 2^32. The conversions
  to and from pairs of 32-bit integers (bigarrays of int64,
  `caml_lxm_next`, `Int64.bits_of_float`, bytes) become trivial. For the
  real programs below, the whole runtime was ported (`int64.js`,
  `mlBytes.js`, `ieee_754.js`, `json.ml`; `caml_int64_create_lo_mi_hi`
  keeps its arguments). The port passes the test suite and gives the same
  output as native code on a test of 1.78 million results, covering every
  operation on edge and random values.
- **One field holding a BigInt** in the signed 64-bit range, normalized
  with `BigInt.asIntN(64, …)` after each operation, in the
  micro-benchmark only. A BigInt used directly as the value, without the
  object around it, was not measured.

## V8 mechanism

### Object size

`%DebugPrint` gives the size of an object once V8 has fixed the size of
the instances of a class (after the first instances):

| Representation | Node.js (64-bit fields) | d8 with pointer compression |
|---|--:|--:|
| three fields and `caml_custom` | 56 bytes | 28 bytes |
| three fields | 48 bytes | 24 bytes |
| two fields | 40 bytes | 20 bytes, and a `HeapNumber` per field (below) |

### Small integers

V8 stores a small integer (Smi) directly in the field of an object. With
pointer compression, which Chrome enables, a Smi has 31 bits (values in
[−2^30, 2^30)); Node.js is built without pointer compression, and its
Smis have 32 bits
([`SmiTagging<4>`, `SmiTagging<8>`](https://github.com/v8/v8/blob/9a59d631cd1de170232e819cdbe0a8e819dc477e/include/v8-internal.h#L85-L182)).
`%IsSmi(1 << 30)` is false on the d8 binaries of V8 14.7 and 15.8 used
below, and true on Node.js 26.

The 24- and 16-bit fields of the current representation are always Smis.
A signed 32-bit half is not a Smi on Chrome when it is outside
[−2^30, 2^30), which is the case of half of the random values. A field
that receives such a number gets the "double" representation, and its
value is then stored in a `HeapNumber`, a separate object allocated with
the object that holds it (in optimized code:
[`BuildPropertyStore`](https://github.com/v8/v8/blob/9a59d631cd1de170232e819cdbe0a8e819dc477e/src/compiler/js-native-context-specialization.cc#L3302),
"Allocate a HeapNumber for the new property"). The representation belongs
to the map, shared by all the objects of the class, so once one value has
been large, every value is boxed, small ones included. `%DebugPrint`, on
a d8 built from source with pointer compression (V8 15.6), shows
`#lo: 0x… <HeapNumber 1786511599.0>` for a two-field object, and
`#lo: <HeapNumber 3.0>` for a later one holding 3; Node.js shows
`#lo: 1786511599`. A two-field int64 is thus three objects instead of one
on Chrome. The `small` and `large` kernels below measure this.

## Benchmark

`int64.js` implements each representation behind the runtime's
primitives (`caml_int64_add(x, y)` calls `x.add(y)`, …) and runs kernels
that call them, as the generated code does. The kernels are:

- `sha512`: one SHA-512 compression (80 rounds of rotations, `xor`,
  `and`, `or`, additions) per iteration, as in digestif;
- `splitmix`: SplitMix64 (additions, shifts, two multiplications);
- `fnv`: FNV-1a over bytes (`Int64.of_int`, `xor`, multiplication);
- `sum`: sum of an array of 1024 int64, and count of those below a
  threshold (`compare`);
- `update`: `a.(j) <- Int64.add a.(j) d` on an array of 65536 int64
  (old values replaced by new ones, which stresses the garbage
  collector);
- `conv`: `create_lo_hi`, `lo32`, `hi32`, `Int64.to_int`,
  `Int64.to_float`;
- `bytes`: `Bytes.get_int64_le` and `Bytes.set_int64_le`;
- `div`: `Int64.div` by a divisor below 2^20, and `Int64.rem` by one above
  2^32;
- `to_string`: `Int64.to_string` (`caml_int64_unsigned_digits`);
- `small`, `large`: allocating int64 from pairs of 32-bit integers, and
  reading them; with `small`, both halves are in [−2^29, 2^29);
- `poly`: `Hashtbl.hash` and `compare` on blocks containing int64, as in
  `hash.js` and `compare.js`, where the access to `caml_custom` also sees
  bigarray-like objects with their own `caml_custom` field, blocks and
  numbers.

The representations are `own` (before #2690), `proto` (since #2690),
`two` and `bigint`, and `control`, a copy of `own` under another class
name, as an A/A test. `node int64.js check` checks that all the
representations compute the same results. `own`, `control` and `proto`
share their methods, installed with `Object.assign` and constructing
through a variable holding the class; `two` and `bigint` are class
bodies.

## Results

Times in ns per iteration (µs for `sha512`): the minimum, over 4
interleaved sweeps, of the median of 10 rounds in one process, with the
change against `own`. The machine was shared with other jobs (load
average about 2 to 3 during this sweep; earlier sweeps, with loads up to
18, agree on the effects discussed below). The `control` column gives the
noise: mostly within ±10%, once +19%. Differences of this size are not
significant.

#### Node.js 26.13 (V8 14.6, 32-bit Smis)

| Kernel | own | control | proto | two |
|---|--:|--:|--:|--:|
| sha512 | 30.2 µs | 31.2 µs (+3%) | 27.4 µs (−9%) | 23.1 µs (−23%) |
| splitmix | 84.7 | 79.5 (−6%) | 84.4 (−0%) | 41.5 (−51%) |
| fnv | 13.8 | 15.3 (+10%) | 13.7 (−1%) | 7.0 (−49%) |
| sum | 9.5 | 9.7 (+1%) | 7.9 (−17%) | 14.2 (+49%) |
| update | 21.8 | 22.0 (+1%) | 20.0 (−8%) | 17.4 (−20%) |
| conv | 4.8 | 4.6 (−4%) | 4.5 (−6%) | 2.0 (−57%) |
| bytes | 5.4 | 5.7 (+6%) | 5.6 (+4%) | 7.2 (+34%) |
| div | 115 | 128 (+11%) | 111 (−3%) | 87.4 (−24%) |
| to_string | 73.9 | 72.8 (−1%) | 76.9 (+4%) | 62.3 (−16%) |
| small | 10.9 | 11.0 (+1%) | 10.0 (−9%) | 9.6 (−12%) |
| large | 10.8 | 10.1 (−7%) | 10.7 (−1%) | 9.7 (−11%) |
| poly | 84.7 | 82.2 (−3%) | 79.4 (−6%) | 78.1 (−8%) |

#### d8 14.7.58 (31-bit Smis)

| Kernel | own | control | proto | two |
|---|--:|--:|--:|--:|
| sha512 | 21.1 µs | 21.8 µs (+3%) | 19.1 µs (−9%) | 29.7 µs (+41%) |
| splitmix | 60.0 | 56.7 (−6%) | 55.4 (−8%) | 44.2 (−26%) |
| fnv | 11.8 | 11.3 (−4%) | 10.7 (−10%) | 9.2 (−22%) |
| sum | 6.0 | 6.4 (+7%) | 5.4 (−9%) | 12.3 (+107%) |
| update | 13.1 | 13.1 (+0%) | 12.0 (−8%) | 17.2 (+32%) |
| conv | 4.0 | 4.0 (−0%) | 4.0 (−1%) | 1.9 (−52%) |
| bytes | 5.4 | 5.9 (+10%) | 5.5 (+2%) | 5.3 (−1%) |
| div | 91.0 | 83.4 (−8%) | 89.0 (−2%) | 94.1 (+3%) |
| to_string | 69.8 | 68.6 (−2%) | 68.8 (−1%) | 65.1 (−7%) |
| small | 10.2 | 10.0 (−2%) | 10.4 (+2%) | 10.4 (+1%) |
| large | 10.1 | 10.9 (+8%) | 10.3 (+1%) | 12.9 (+28%) |
| poly | 78.4 | 93.0 (+19%) | 80.2 (+2%) | 94.6 (+21%) |

#### d8 15.8.60 (31-bit Smis)

| Kernel | own | control | proto | two |
|---|--:|--:|--:|--:|
| sha512 | 19.9 µs | 19.6 µs (−2%) | 17.9 µs (−10%) | 28.2 µs (+41%) |
| splitmix | 47.1 | 46.7 (−1%) | 48.8 (+3%) | 46.5 (−1%) |
| fnv | 10.8 | 10.6 (−3%) | 10.4 (−4%) | 8.1 (−25%) |
| sum | 8.6 | 8.6 (+0%) | 5.6 (−35%) | 12.1 (+42%) |
| update | 13.8 | 13.6 (−2%) | 13.4 (−3%) | 19.0 (+37%) |
| conv | 4.1 | 4.1 (−1%) | 4.0 (−2%) | 1.9 (−54%) |
| bytes | 5.6 | 5.6 (−0%) | 5.2 (−7%) | 5.7 (+1%) |
| div | 73.3 | 73.8 (+1%) | 71.6 (−2%) | 78.9 (+8%) |
| to_string | 65.6 | 62.8 (−4%) | 65.9 (+1%) | 63.7 (−3%) |
| small | 11.4 | 11.0 (−3%) | 10.4 (−9%) | 10.4 (−9%) |
| large | 10.5 | 10.7 (+2%) | 10.5 (−0%) | 13.3 (+27%) |
| poly | 89.7 | 89.2 (−1%) | 79.4 (−12%) | 78.8 (−12%) |

#### SpiderMonkey 159.0b5

| Kernel | own | control | proto | two |
|---|--:|--:|--:|--:|
| sha512 | 67.3 µs | 69.9 µs (+4%) | 63.7 µs (−5%) | 59.6 µs (−12%) |
| splitmix | 144 | 143 (−0%) | 143 (−0%) | 110 (−24%) |
| fnv | 41.9 | 40.9 (−2%) | 36.8 (−12%) | 29.5 (−29%) |
| sum | 22.1 | 22.2 (+0%) | 18.4 (−17%) | 24.3 (+10%) |
| update | 20.2 | 19.9 (−1%) | 18.8 (−7%) | 22.5 (+11%) |
| conv | 20.4 | 20.6 (+1%) | 18.4 (−10%) | 15.1 (−26%) |
| bytes | 28.3 | 27.5 (−3%) | 25.7 (−9%) | 23.9 (−15%) |
| div | 208 | 196 (−6%) | 203 (−3%) | 168 (−19%) |
| to_string | 178 | 166 (−7%) | 170 (−5%) | 165 (−7%) |
| small | 23.3 | 24.5 (+5%) | 21.9 (−6%) | 20.9 (−10%) |
| large | 24.5 | 23.8 (−3%) | 22.5 (−8%) | 23.2 (−5%) |
| poly | 129 | 120 (−7%) | 129 (+0%) | 130 (+1%) |

#### JavaScriptCore 324672

| Kernel | own | control | proto | two |
|---|--:|--:|--:|--:|
| sha512 | 5.5 µs | 5.6 µs (+2%) | 5.9 µs (+7%) | 6.1 µs (+10%) |
| splitmix | 25.4 | 27.8 (+9%) | 25.8 (+1%) | 18.2 (−28%) |
| fnv | 9.9 | 9.6 (−3%) | 9.6 (−2%) | 6.1 (−38%) |
| sum | 7.4 | 7.5 (+0%) | 7.3 (−2%) | 11.1 (+50%) |
| update | 10.6 | 11.0 (+5%) | 10.7 (+2%) | 10.3 (−3%) |
| conv | 3.4 | 3.3 (−2%) | 3.1 (−7%) | 1.4 (−60%) |
| bytes | 4.3 | 4.3 (−2%) | 4.0 (−8%) | 3.9 (−11%) |
| div | 108 | 111 (+2%) | 98.6 (−9%) | 99.6 (−8%) |
| to_string | 111 | 114 (+3%) | 112 (+1%) | 115 (+3%) |
| small | 8.6 | 8.3 (−3%) | 8.2 (−5%) | 7.6 (−11%) |
| large | 8.9 | 8.8 (−2%) | 9.4 (+6%) | 8.0 (−11%) |
| poly | 97.1 | 92.3 (−5%) | 90.7 (−7%) | 85.8 (−12%) |

- **`caml_custom` on the prototype** (`proto`): no slowdown beyond the
  noise on any engine; faster on `sum` on V8 and SpiderMonkey (−9% to
  −35%), and on `sha512` on V8 (−9% to −10%). The polymorphic accesses
  (`poly`), which now find `caml_custom` on the prototype, are not
  slower.
- **Two fields, 32-bit Smis** (Node.js): multiplications and conversions
  are faster (`splitmix` −51%, `fnv` −49%, `conv` −57%), and so is
  `sha512` (−23%). `sum` (+49%) and `bytes` (+34%) are slower; `sum`
  deoptimizes twice in `add`, on an overflow of the sum of the high
  words, but this was not analyzed further.
- **Two fields, 31-bit Smis** (d8 14.7 and 15.8): `sha512` +41%, `sum`
  +42% to +107%, `update` +32% to +37%. `large` is 27% to 28% slower than
  `own` and `small` is not: the cost comes from the halves that are not
  Smis, boxed in `HeapNumber`s. The arithmetic-only kernels keep part of
  their gain (`fnv` −22% to −25%, `splitmix` −1% to −26%), and so do the
  conversions.
- **Two fields on SpiderMonkey and JavaScriptCore**: `small` and `large`
  are equally fast, so values outside [−2^30, 2^30) cost nothing more
  there. Two fields are
  faster in most kernels, except `sum` (+10%, +50%), `update` on
  SpiderMonkey (+11%) and `sha512` on JavaScriptCore (+10%).

**BigInt**, measured in an earlier sweep (load average 6 to 9), as the
ratio of the minimums of `bigint` and `own` in the same sweep:

| Kernel | Node.js | d8 14.7 | d8 15.8 | SpiderMonkey | JavaScriptCore |
|---|--:|--:|--:|--:|--:|
| sha512 | 2.6× | 3.0× | 2.6× | +82% | 47.6× |
| splitmix | +29% | −2% | +36% | +43% | 17.1× |
| fnv | −11% | −18% | −19% | +23% | 8.4× |
| sum | +94% | +71% | +42% | 2.5× | 5.6× |
| update | +38% | +83% | +34% | +66% | 3.6× |
| conv | 24.4× | 26.5× | 24.5× | 4.4× | 57.6× |
| bytes | 10.2× | 9.9× | 12.8× | +82% | 34.9× |
| div | −26% | +6% | +49% | −66% | +76% |
| to_string | −24% | −19% | +2% | −69% | +55% |
| poly | +81% | 2.3× | 2.6× | +52% | 2.8× |

## Real programs

Five programs, compiled from OCaml 5.4 bytecode with `--opt 2` by three
builds of the compiler, which differ only by their runtime (`own`,
`proto`, and the two-field port described above). JavaScriptCore does not
run the compiled programs in our setup, so the engines are Node.js 26.13,
d8 15.8.60 and SpiderMonkey 159.0b5.

- `dig`: `benchmarks/benchmark-others/digestif` (SHA-256, SHA-1, MD5 and
  SHA-512 of 4 MB, twice);
- `sha512`: SHA-512 of 4 MB with digestif, four times;
- `hamming`: `benchmarks/sources/ml/hamming.ml`;
- `random`: the sum of 20 million `Random.int 1000` (each call of
  `caml_lxm_next` returns a new int64);
- `hashtbl`: 2 million lookups in a `Hashtbl` with int64 keys
  (polymorphic hash and compare).

User-mode instructions and cycles (`perf stat`, all threads), median of 3
interleaved runs, as a change against `own`. Instruction counts vary much
less than times on a shared machine. `hamming` and `hashtbl` run for less
than a second, mostly start-up and compilation.

| Program | Engine | `own`: G instructions | `proto` instructions | `two` instructions | `two` cycles |
|---|---|--:|--:|--:|--:|
| dig | Node.js | 40.7 | −2.1% | −16.4% | −18.3% |
| dig | d8 | 40.6 | −2.3% | +0.3% | +34.1% |
| dig | SpiderMonkey | 74.2 | −2.9% | −16.3% | −32.2% |
| sha512 | Node.js | 51.4 | −3.1% | −26.1% | −27.7% |
| sha512 | d8 | 43.2 | +1.2% | +6.7% | +40.7% |
| sha512 | SpiderMonkey | 109.3 | −3.9% | −22.2% | −26.5% |
| hamming | Node.js | 3.1 | −3.3% | −2.8% | −1.2% |
| hamming | d8 | 2.8 | −3.3% | +22.1% | −11.5% |
| hamming | SpiderMonkey | 2.2 | −2.9% | −8.6% | −4.6% |
| random | Node.js | 7.9 | −1.8% | −7.1% | −4.1% |
| random | d8 | 7.5 | −0.6% | −0.5% | +0.8% |
| random | SpiderMonkey | 15.4 | −1.3% | −8.5% | −6.6% |
| hashtbl | Node.js | 3.2 | −3.4% | −10.1% | +15.0% |
| hashtbl | d8 | 3.0 | −3.2% | −4.3% | −22.1% |
| hashtbl | SpiderMonkey | 5.1 | −4.3% | −10.9% | +3.2% |

Wall-clock times (5 interleaved rounds, median of the per-round ratios
against `own`) agree on the large effects: with two fields, `sha512` is
48.6% slower on d8 (slower in 5 rounds out of 5) and 30.8% and 41.7%
faster on Node.js and SpiderMonkey; `dig` is 13.3% slower on d8 (5 out
of 5) and 14.7% faster on Node.js. With `proto`, no program was slower
than with `own` on any engine (from −1.3% to −27%, with a load average
of about 5, so the larger gains are noise).

With 3 runs, the cycles of `proto` on d8 were 8% to 10% higher than
`own` for `dig` and `sha512`, against fewer instructions. Eight more
interleaved rounds of these two programs gave the opposite: `proto` takes
2% (`sha512`) and 3% (`dig`) fewer cycles, and less wall-clock time.

## Other ideas

- **BigInt** (above): slower than the current representation in most
  kernels on every engine, and by 4× to 58× in those that convert from or
  to numbers (`conv`, `bytes`). It is faster only in `fnv`, `div` and
  `to_string`, on some engines.
- **`Int64.bswap`**: digestif's SHA-512 swaps the bytes of each word it
  reads, and `caml_int64_bswap` (`runtime/js/ints.js`) goes through two
  arrays of 8 bytes. Swapping the two 32-bit halves with
  `caml_int32_bswap` instead changed neither the instruction count
  (within 0.3%) nor the run time of the SHA-512 programs, on Node.js and
  d8.

## Verdict

**`caml_custom` on the prototype: validated** (changed in #2690). An
int64 is 8 bytes smaller on Node.js and 4 bytes smaller with pointer
compression, the constructor does one store less, and the real programs
execute 0.6% to 4.3% fewer instructions on Node.js, d8 and SpiderMonkey
(except +1.2% for `sha512` on d8, which takes fewer cycles). No slowdown
was measured, including at the polymorphic accesses to `caml_custom`.

**Three fields of 24, 24 and 16 bits: validated** on V8 with pointer
compression, that is, in Chrome. Two 32-bit fields make SHA-512 40% to
49% slower there, because the halves outside [−2^30, 2^30) are not Smis
and each one is allocated as a `HeapNumber`. Two fields would be faster
on Node.js, SpiderMonkey and JavaScriptCore (the SHA-512 program takes
28% fewer cycles on Node.js, 27% fewer on SpiderMonkey). A single
representation has to serve all engines, so the runtime keeps three
fields.

**BigInt: counterproductive.** Slower in most kernels, by up to 58×.
