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

// Representations of Int64.t (see README.md). The runtime represents an
// int64 as an object of class MlInt64 (runtime/js/int64.js). We compare:
//
//   own      three fields of 24, 24 and 16 bits, and a field caml_custom
//            in each object (the runtime before #2690)
//   proto    the same three fields, caml_custom on the prototype
//   two      two fields holding the low and the high 32 bits, as signed
//            32-bit integers, caml_custom on the prototype
//   bigint   one field holding a BigInt, caml_custom on the prototype
//   control  a copy of [own] under another class, to estimate the noise
//
// Each kernel calls the primitives through functions [caml_int64_add(x, y)
// = x.add(y)], ..., as the generated code does. A variant is KERNEL-REPR.
// All representations of a kernel must return the same checksum.
//
// On Node.js, with the harness of ../common.js (one process per variant):
//
//   node int64.js                          all variants
//   VARIANTS=sha512-own,sha512-two node int64.js
//
// On other JavaScript shells, one variant per run, printing its time in
// ns/iter (the median of 10 rounds):
//
//   d8 int64.js -- sha512-own              (V8)
//   sm int64.js sha512-own                 (SpiderMonkey)
//   jsc int64.js -- sha512-own             (JavaScriptCore)
//
// Checking that all the representations compute the same results:
//
//   node int64.js check

// Three fields of 24, 24 and 16 bits. [C] is the class; its constructor
// masks the fields (and adds caml_custom in the [own] representation).
function methods3(C) {
  const offset = 2 ** -24;
  Object.assign(C.prototype, {
    ucompare(x) {
      if (this.hi > x.hi) return 1;
      if (this.hi < x.hi) return -1;
      if (this.mi > x.mi) return 1;
      if (this.mi < x.mi) return -1;
      if (this.lo > x.lo) return 1;
      if (this.lo < x.lo) return -1;
      return 0;
    },
    equal(x) {
      return this.lo === x.lo && this.mi === x.mi && this.hi === x.hi;
    },
    compare(x) {
      const hi = this.hi << 16;
      const xhi = x.hi << 16;
      if (hi > xhi) return 1;
      if (hi < xhi) return -1;
      if (this.mi > x.mi) return 1;
      if (this.mi < x.mi) return -1;
      if (this.lo > x.lo) return 1;
      if (this.lo < x.lo) return -1;
      return 0;
    },
    neg() {
      const lo = -this.lo;
      const mi = -this.mi + (lo >> 24);
      const hi = -this.hi + (mi >> 24);
      return new C(lo, mi, hi);
    },
    add(x) {
      const lo = this.lo + x.lo;
      const mi = this.mi + x.mi + (lo >> 24);
      const hi = this.hi + x.hi + (mi >> 24);
      return new C(lo, mi, hi);
    },
    sub(x) {
      const lo = this.lo - x.lo;
      const mi = this.mi - x.mi + (lo >> 24);
      const hi = this.hi - x.hi + (mi >> 24);
      return new C(lo, mi, hi);
    },
    mul(x) {
      const lo = this.lo * x.lo;
      const mi = ((lo * offset) | 0) + this.mi * x.lo + this.lo * x.mi;
      const hi =
        ((mi * offset) | 0) + this.hi * x.lo + this.mi * x.mi + this.lo * x.hi;
      return new C(lo, mi, hi);
    },
    isZero() {
      return (this.lo | this.mi | this.hi) === 0;
    },
    and(x) {
      return new C(this.lo & x.lo, this.mi & x.mi, this.hi & x.hi);
    },
    or(x) {
      return new C(this.lo | x.lo, this.mi | x.mi, this.hi | x.hi);
    },
    xor(x) {
      return new C(this.lo ^ x.lo, this.mi ^ x.mi, this.hi ^ x.hi);
    },
    shift_left(s) {
      s = s & 63;
      if (s === 0) return this;
      if (s < 24)
        return new C(
          this.lo << s,
          (this.mi << s) | (this.lo >> (24 - s)),
          (this.hi << s) | (this.mi >> (24 - s)),
        );
      if (s < 48)
        return new C(
          0,
          this.lo << (s - 24),
          (this.mi << (s - 24)) | (this.lo >> (48 - s)),
        );
      return new C(0, 0, this.lo << (s - 48));
    },
    shift_right_unsigned(s) {
      s = s & 63;
      if (s === 0) return this;
      if (s < 24)
        return new C(
          (this.lo >> s) | (this.mi << (24 - s)),
          (this.mi >> s) | (this.hi << (24 - s)),
          this.hi >> s,
        );
      if (s < 48)
        return new C(
          (this.mi >> (s - 24)) | (this.hi << (48 - s)),
          this.hi >> (s - 24),
          0,
        );
      return new C(this.hi >> (s - 48), 0, 0);
    },
    toUnsignedFloat() {
      return this.hi * 0x1000000000000 + this.mi * 0x1000000 + this.lo;
    },
    udivmod(x) {
      let quotient, modulus;
      if (x.hi === 0 && x.mi < 0x20) {
        const d = x.mi * 0x1000000 + x.lo;
        const qh = Math.floor(this.hi / d);
        let r = (this.hi - qh * d) * 0x1000000 + this.mi;
        const qm = Math.floor(r / d);
        r = (r - qm * d) * 0x1000000 + this.lo;
        const ql = Math.floor(r / d);
        r -= ql * d;
        quotient = new C(ql, qm, qh);
        modulus = new C(r, r / 0x1000000, 0);
      } else {
        let q = Math.floor(this.toUnsignedFloat() / x.toUnsignedFloat());
        if (q > 0) q--;
        quotient = new C(q, q / 0x1000000, 0);
        modulus = this.sub(quotient.mul(x));
        while (modulus.ucompare(x) >= 0) {
          modulus = modulus.sub(x);
          quotient = quotient.add(C.ONE);
        }
      }
      return { quotient, modulus };
    },
    div(y) {
      let x = this;
      const sign = x.hi ^ y.hi;
      if (x.hi & 0x8000) x = x.neg();
      if (y.hi & 0x8000) y = y.neg();
      let q = x.udivmod(y).quotient;
      if (sign & 0x8000) q = q.neg();
      return q;
    },
    mod(y) {
      let x = this;
      const sign = x.hi;
      if (x.hi & 0x8000) x = x.neg();
      if (y.hi & 0x8000) y = y.neg();
      let r = x.udivmod(y).modulus;
      if (sign & 0x8000) r = r.neg();
      return r;
    },
    toInt() {
      return this.lo | (this.mi << 24);
    },
    toFloat() {
      return (this.hi << 16) * 2 ** 32 + this.mi * 2 ** 24 + this.lo;
    },
    lo32() {
      return this.lo | ((this.mi & 0xff) << 24);
    },
    hi32() {
      return ((this.mi >>> 8) & 0xffff) | (this.hi << 16);
    },
  });
  C.ONE = new C(1, 0, 0);
  return {
    of_int32: (x) =>
      new C(x & 0xffffff, (x >> 24) & 0xffffff, (x >> 31) & 0xffff),
    create_lo_hi: (lo, hi) =>
      new C(
        lo & 0xffffff,
        ((lo >>> 24) & 0xff) | ((hi & 0xffff) << 8),
        (hi >>> 16) & 0xffff,
      ),
    // caml_bytes_get64u / caml_bytes_set64u (little-endian)
    get64: (b, i) =>
      new C(
        b[i] | (b[i + 1] << 8) | (b[i + 2] << 16),
        b[i + 3] | (b[i + 4] << 8) | (b[i + 5] << 16),
        b[i + 6] | (b[i + 7] << 8),
      ),
    set64: (a, i, x) => {
      const lo = x.lo,
        mi = x.mi,
        hi = x.hi;
      a[i] = lo;
      a[i + 1] = lo >> 8;
      a[i + 2] = lo >> 16;
      a[i + 3] = mi;
      a[i + 4] = mi >> 8;
      a[i + 5] = mi >> 16;
      a[i + 6] = hi;
      a[i + 7] = hi >> 8;
    },
  };
}

class MlInt64Own {
  constructor(lo, mi, hi) {
    this.lo = lo & 0xffffff;
    this.mi = mi & 0xffffff;
    this.hi = hi & 0xffff;
    this.caml_custom = "_j";
  }
}

// The same as MlInt64Own (A/A control)
class MlInt64Control {
  constructor(lo, mi, hi) {
    this.lo = lo & 0xffffff;
    this.mi = mi & 0xffffff;
    this.hi = hi & 0xffff;
    this.caml_custom = "_j";
  }
}

class MlInt64Proto {
  constructor(lo, mi, hi) {
    this.lo = lo & 0xffffff;
    this.mi = mi & 0xffffff;
    this.hi = hi & 0xffff;
  }
}
MlInt64Proto.prototype.caml_custom = "_j";

// Two fields: the low and the high 32 bits, as signed 32-bit integers
class MlInt64Two {
  constructor(lo, hi) {
    this.lo = lo | 0;
    this.hi = hi | 0;
  }

  ucompare(x) {
    if (this.hi !== x.hi) return this.hi >>> 0 > x.hi >>> 0 ? 1 : -1;
    if (this.lo !== x.lo) return this.lo >>> 0 > x.lo >>> 0 ? 1 : -1;
    return 0;
  }

  equal(x) {
    return this.lo === x.lo && this.hi === x.hi;
  }

  compare(x) {
    if (this.hi > x.hi) return 1;
    if (this.hi < x.hi) return -1;
    if (this.lo !== x.lo) return this.lo >>> 0 > x.lo >>> 0 ? 1 : -1;
    return 0;
  }

  neg() {
    const lo = -this.lo | 0;
    return new MlInt64Two(lo, ~this.hi + (lo === 0 ? 1 : 0));
  }

  add(x) {
    const lo = (this.lo + x.lo) | 0;
    return new MlInt64Two(
      lo,
      this.hi + x.hi + (lo >>> 0 < this.lo >>> 0 ? 1 : 0),
    );
  }

  sub(x) {
    const lo = (this.lo - x.lo) | 0;
    return new MlInt64Two(
      lo,
      this.hi - x.hi - (this.lo >>> 0 < x.lo >>> 0 ? 1 : 0),
    );
  }

  mul(x) {
    // The high 32 bits of the product of the low words, read as unsigned
    // (caml_lxm_umulh), plus the low 32 bits of the cross products
    const a = this.lo,
      b = x.lo;
    const a0 = a & 0xffff,
      a1 = a >>> 16,
      b0 = b & 0xffff,
      b1 = b >>> 16;
    const m1 = a1 * b0 + ((a0 * b0) >>> 16);
    const m2 = a0 * b1 + (m1 & 0xffff);
    const h = a1 * b1 + (m1 >>> 16) + (m2 >>> 16);
    return new MlInt64Two(
      Math.imul(a, b),
      h + Math.imul(a, x.hi) + Math.imul(this.hi, b),
    );
  }

  isZero() {
    return (this.lo | this.hi) === 0;
  }

  and(x) {
    return new MlInt64Two(this.lo & x.lo, this.hi & x.hi);
  }

  or(x) {
    return new MlInt64Two(this.lo | x.lo, this.hi | x.hi);
  }

  xor(x) {
    return new MlInt64Two(this.lo ^ x.lo, this.hi ^ x.hi);
  }

  shift_left(s) {
    s = s & 63;
    if (s === 0) return this;
    if (s < 32)
      return new MlInt64Two(
        this.lo << s,
        (this.hi << s) | (this.lo >>> (32 - s)),
      );
    return new MlInt64Two(0, this.lo << (s - 32));
  }

  shift_right_unsigned(s) {
    s = s & 63;
    if (s === 0) return this;
    if (s < 32)
      return new MlInt64Two(
        (this.lo >>> s) | (this.hi << (32 - s)),
        this.hi >>> s,
      );
    return new MlInt64Two(this.hi >>> (s - 32), 0);
  }

  toUnsignedFloat() {
    return (this.hi >>> 0) * 0x100000000 + (this.lo >>> 0);
  }

  udivmod(x) {
    let quotient, modulus;
    if (x.hi === 0) {
      // Divisor d below 2^32: divide 16 bits at a time; each partial
      // dividend r * 2^16 + digit, with r < d, is below 2^48
      const d = x.lo >>> 0;
      const h = this.hi >>> 0,
        l = this.lo >>> 0;
      const q3 = Math.floor(h / d);
      let r = h - q3 * d;
      r = r * 0x10000 + (l >>> 16);
      const q1 = Math.floor(r / d);
      r -= q1 * d;
      r = r * 0x10000 + (l & 0xffff);
      const q0 = Math.floor(r / d);
      r -= q0 * d;
      quotient = new MlInt64Two(q1 * 0x10000 + q0, q3);
      modulus = new MlInt64Two(r, 0);
    } else {
      // The quotient is below 2^32
      let q = Math.floor(this.toUnsignedFloat() / x.toUnsignedFloat());
      if (q > 0) q--;
      quotient = new MlInt64Two(q, 0);
      modulus = this.sub(quotient.mul(x));
      while (modulus.ucompare(x) >= 0) {
        modulus = modulus.sub(x);
        quotient = quotient.add(MlInt64Two.ONE);
      }
    }
    return { quotient, modulus };
  }

  div(y) {
    let x = this;
    const sign = x.hi ^ y.hi;
    if (x.hi < 0) x = x.neg();
    if (y.hi < 0) y = y.neg();
    let q = x.udivmod(y).quotient;
    if (sign < 0) q = q.neg();
    return q;
  }

  mod(y) {
    let x = this;
    const sign = x.hi;
    if (x.hi < 0) x = x.neg();
    if (y.hi < 0) y = y.neg();
    let r = x.udivmod(y).modulus;
    if (sign < 0) r = r.neg();
    return r;
  }

  toInt() {
    return this.lo;
  }

  toFloat() {
    return this.hi * 0x100000000 + (this.lo >>> 0);
  }

  lo32() {
    return this.lo;
  }

  hi32() {
    return this.hi;
  }
}
MlInt64Two.prototype.caml_custom = "_j";
MlInt64Two.ONE = new MlInt64Two(1, 0);

const two = {
  of_int32: (x) => new MlInt64Two(x, x >> 31),
  create_lo_hi: (lo, hi) => new MlInt64Two(lo, hi),
  get64: (b, i) =>
    new MlInt64Two(
      b[i] | (b[i + 1] << 8) | (b[i + 2] << 16) | (b[i + 3] << 24),
      b[i + 4] | (b[i + 5] << 8) | (b[i + 6] << 16) | (b[i + 7] << 24),
    ),
  set64: (a, i, x) => {
    const lo = x.lo,
      hi = x.hi;
    a[i] = lo;
    a[i + 1] = lo >> 8;
    a[i + 2] = lo >> 16;
    a[i + 3] = lo >> 24;
    a[i + 4] = hi;
    a[i + 5] = hi >> 8;
    a[i + 6] = hi >> 16;
    a[i + 7] = hi >> 24;
  },
};

// One field holding a BigInt in the signed 64-bit range
class MlInt64Big {
  constructor(v) {
    this.v = v;
  }
  ucompare(x) {
    const a = BigInt.asUintN(64, this.v),
      b = BigInt.asUintN(64, x.v);
    return a > b ? 1 : a < b ? -1 : 0;
  }
  equal(x) {
    return this.v === x.v;
  }
  compare(x) {
    return this.v > x.v ? 1 : this.v < x.v ? -1 : 0;
  }
  neg() {
    return new MlInt64Big(BigInt.asIntN(64, -this.v));
  }
  add(x) {
    return new MlInt64Big(BigInt.asIntN(64, this.v + x.v));
  }
  sub(x) {
    return new MlInt64Big(BigInt.asIntN(64, this.v - x.v));
  }
  mul(x) {
    return new MlInt64Big(BigInt.asIntN(64, this.v * x.v));
  }
  isZero() {
    return this.v === 0n;
  }
  and(x) {
    return new MlInt64Big(this.v & x.v);
  }
  or(x) {
    return new MlInt64Big(this.v | x.v);
  }
  xor(x) {
    return new MlInt64Big(this.v ^ x.v);
  }
  shift_left(s) {
    return new MlInt64Big(BigInt.asIntN(64, this.v << BigInt(s & 63)));
  }
  shift_right_unsigned(s) {
    return new MlInt64Big(
      BigInt.asIntN(64, BigInt.asUintN(64, this.v) >> BigInt(s & 63)),
    );
  }
  div(y) {
    return new MlInt64Big(BigInt.asIntN(64, this.v / y.v));
  }
  mod(y) {
    return new MlInt64Big(this.v % y.v);
  }
  toInt() {
    return Number(BigInt.asIntN(32, this.v));
  }
  toFloat() {
    return Number(this.v);
  }
  lo32() {
    return Number(BigInt.asIntN(32, this.v));
  }
  hi32() {
    return Number(this.v >> 32n);
  }
}
MlInt64Big.prototype.caml_custom = "_j";

const bigint = {
  of_int32: (x) => new MlInt64Big(BigInt(x)),
  create_lo_hi: (lo, hi) =>
    new MlInt64Big((BigInt(hi) << 32n) | BigInt(lo >>> 0)),
  digits: (x) => BigInt.asUintN(64, x.v).toString(),
  get64: (b, i) =>
    new MlInt64Big(
      (BigInt(
        b[i + 4] | (b[i + 5] << 8) | (b[i + 6] << 16) | (b[i + 7] << 24),
      ) <<
        32n) |
        BigInt(
          (b[i] | (b[i + 1] << 8) | (b[i + 2] << 16) | (b[i + 3] << 24)) >>> 0,
        ),
    ),
  set64: (a, i, x) => {
    const lo = Number(BigInt.asIntN(32, x.v)),
      hi = Number(x.v >> 32n);
    a[i] = lo;
    a[i + 1] = lo >> 8;
    a[i + 2] = lo >> 16;
    a[i + 3] = lo >> 24;
    a[i + 4] = hi;
    a[i + 5] = hi >> 8;
    a[i + 6] = hi >> 16;
    a[i + 7] = hi >> 24;
  },
};

// The primitives of runtime/js/int64.js, on top of a representation
function primitives(R) {
  const K8 = R.of_int32(100000000);
  return {
    add: (x, y) => x.add(y),
    sub: (x, y) => x.sub(y),
    mul: (x, y) => x.mul(y),
    and: (x, y) => x.and(y),
    or: (x, y) => x.or(y),
    xor: (x, y) => x.xor(y),
    shift_left: (x, s) => x.shift_left(s),
    shift_right_unsigned: (x, s) => x.shift_right_unsigned(s),
    compare: (x, y) => x.compare(y),
    equal: (x, y) => +x.equal(y),
    div: (x, y) => x.div(y),
    mod: (x, y) => x.mod(y),
    to_int32: (x) => x.toInt(),
    to_float: (x) => x.toFloat(),
    lo32: (x) => x.lo32(),
    hi32: (x) => x.hi32(),
    hash: (x) => x.lo32() ^ x.hi32(),
    of_int32: R.of_int32,
    create_lo_hi: R.create_lo_hi,
    get64: R.get64,
    set64: R.set64,
    // Unsigned decimal digits (caml_int64_unsigned_digits, base 10)
    digits:
      R.digits ||
      ((x) => {
        const f = x.toUnsignedFloat();
        if (f < 2 ** 53) return f.toString();
        const p = x.udivmod(K8);
        const r = p.modulus.toUnsignedFloat().toString();
        return (
          p.quotient.toUnsignedFloat().toString() +
          "00000000".slice(r.length) +
          r
        );
      }),
  };
}

const REPRS = {
  own: () => primitives(methods3(MlInt64Own)),
  control: () => primitives(methods3(MlInt64Control)),
  proto: () => primitives(methods3(MlInt64Proto)),
  two: () => primitives(two),
  bigint: () => primitives(bigint),
};

// Constants built from their two 32-bit halves
function k(I, hi, lo) {
  return I.create_lo_hi(lo | 0, hi | 0);
}

// The SHA-512 constants (FIPS 180-4), as pairs (high, low)
const SHA512_K = [
  0x428a2f98, 0xd728ae22, 0x71374491, 0x23ef65cd, 0xb5c0fbcf, 0xec4d3b2f,
  0xe9b5dba5, 0x8189dbbc, 0x3956c25b, 0xf348b538, 0x59f111f1, 0xb605d019,
  0x923f82a4, 0xaf194f9b, 0xab1c5ed5, 0xda6d8118, 0xd807aa98, 0xa3030242,
  0x12835b01, 0x45706fbe, 0x243185be, 0x4ee4b28c, 0x550c7dc3, 0xd5ffb4e2,
  0x72be5d74, 0xf27b896f, 0x80deb1fe, 0x3b1696b1, 0x9bdc06a7, 0x25c71235,
  0xc19bf174, 0xcf692694, 0xe49b69c1, 0x9ef14ad2, 0xefbe4786, 0x384f25e3,
  0x0fc19dc6, 0x8b8cd5b5, 0x240ca1cc, 0x77ac9c65, 0x2de92c6f, 0x592b0275,
  0x4a7484aa, 0x6ea6e483, 0x5cb0a9dc, 0xbd41fbd4, 0x76f988da, 0x831153b5,
  0x983e5152, 0xee66dfab, 0xa831c66d, 0x2db43210, 0xb00327c8, 0x98fb213f,
  0xbf597fc7, 0xbeef0ee4, 0xc6e00bf3, 0x3da88fc2, 0xd5a79147, 0x930aa725,
  0x06ca6351, 0xe003826f, 0x14292967, 0x0a0e6e70, 0x27b70a85, 0x46d22ffc,
  0x2e1b2138, 0x5c26c926, 0x4d2c6dfc, 0x5ac42aed, 0x53380d13, 0x9d95b3df,
  0x650a7354, 0x8baf63de, 0x766a0abb, 0x3c77b2a8, 0x81c2c92e, 0x47edaee6,
  0x92722c85, 0x1482353b, 0xa2bfe8a1, 0x4cf10364, 0xa81a664b, 0xbc423001,
  0xc24b8b70, 0xd0f89791, 0xc76c51a3, 0x0654be30, 0xd192e819, 0xd6ef5218,
  0xd6990624, 0x5565a910, 0xf40e3585, 0x5771202a, 0x106aa070, 0x32bbd1b8,
  0x19a4c116, 0xb8d2d0c8, 0x1e376c08, 0x5141ab53, 0x2748774c, 0xdf8eeb99,
  0x34b0bcb5, 0xe19b48a8, 0x391c0cb3, 0xc5c95a63, 0x4ed8aa4a, 0xe3418acb,
  0x5b9cca4f, 0x7763e373, 0x682e6ff3, 0xd6b2b8a3, 0x748f82ee, 0x5defb2fc,
  0x78a5636f, 0x43172f60, 0x84c87814, 0xa1f0ab72, 0x8cc70208, 0x1a6439ec,
  0x90befffa, 0x23631e28, 0xa4506ceb, 0xde82bde9, 0xbef9a3f7, 0xb2c67915,
  0xc67178f2, 0xe372532b, 0xca273ece, 0xea26619c, 0xd186b8c7, 0x21c0c207,
  0xeada7dd6, 0xcde0eb1e, 0xf57d4f7f, 0xee6ed178, 0x06f067aa, 0x72176fba,
  0x0a637dc5, 0xa2c898a6, 0x113f9804, 0xbef90dae, 0x1b710b35, 0x131c471b,
  0x28db77f5, 0x23047d84, 0x32caab7b, 0x40c72493, 0x3c9ebe0a, 0x15c9bebc,
  0x431d67c4, 0x9c100d4c, 0x4cc5d4be, 0xcb3e42b6, 0x597f299c, 0xfc657e2a,
  0x5fcb6fab, 0x3ad6faec, 0x6c44198c, 0x4a475817,
];

const SHA512_H0 = [
  0x6a09e667, 0xf3bcc908, 0xbb67ae85, 0x84caa73b, 0x3c6ef372, 0xfe94f82b,
  0xa54ff53a, 0x5f1d36f1, 0x510e527f, 0xade682d1, 0x9b05688c, 0x2b3e6c1f,
  0x1f83d9ab, 0xfb41bd6b, 0x5be0cd19, 0x137e2179,
];

function fields(I, range) {
  const src = new Int32Array(2048);
  for (let i = 0; i < 2048; i++) {
    const x = Math.imul(i, 0x9e3779b9);
    src[i] = range ? x % range : x;
  }
  const a = new Array(1024).fill(I.of_int32(0));
  return (n) => {
    let acc = 0;
    for (let i = 0; i < n; i++) {
      const j = i & 1023;
      const v = a[j];
      acc = (acc + I.lo32(v) + I.hi32(v)) | 0;
      a[j] = I.create_lo_hi(src[2 * j], src[2 * j + 1] + (i & 0xffff));
    }
    return acc;
  };
}

const kernels = {
  // SHA-512 (as in digestif): one compression of a 128-byte block per
  // iteration, read with get64; xor, and, or, add and rotations
  sha512: (I) => {
    const K = [];
    for (let t = 0; t < 80; t++)
      K.push(k(I, SHA512_K[2 * t], SHA512_K[2 * t + 1]));
    const H0 = [];
    for (let t = 0; t < 8; t++)
      H0.push(k(I, SHA512_H0[2 * t], SHA512_H0[2 * t + 1]));
    const block0 = new Uint8Array(128);
    for (let i = 0; i < 128; i++) block0[i] = (i * 37 + 11) & 0xff;
    const block = new Uint8Array(128);
    const { add, xor, and, or, shift_left: shl, shift_right_unsigned: shr } = I;
    const ror = (x, n) => or(shr(x, n), shl(x, 64 - n));
    const W = new Array(80).fill(H0[0]);
    return (n) => {
      const H = H0.slice();
      block.set(block0);
      for (let it = 0; it < n; it++) {
        block[it & 127] = it;
        for (let t = 0; t < 16; t++) W[t] = I.get64(block, 8 * t);
        for (let t = 16; t < 80; t++) {
          const w15 = W[t - 15],
            w2 = W[t - 2];
          const s0 = xor(xor(ror(w15, 1), ror(w15, 8)), shr(w15, 7));
          const s1 = xor(xor(ror(w2, 19), ror(w2, 61)), shr(w2, 6));
          W[t] = add(add(add(W[t - 16], s0), W[t - 7]), s1);
        }
        let a = H[0],
          b = H[1],
          c = H[2],
          d = H[3],
          e = H[4],
          f = H[5],
          g = H[6],
          h = H[7];
        for (let t = 0; t < 80; t++) {
          const S1 = xor(xor(ror(e, 14), ror(e, 18)), ror(e, 41));
          const ch = xor(g, and(e, xor(f, g)));
          const t1 = add(add(add(add(h, S1), ch), K[t]), W[t]);
          const S0 = xor(xor(ror(a, 28), ror(a, 34)), ror(a, 39));
          const maj = or(and(a, b), and(c, or(a, b)));
          const t2 = add(S0, maj);
          h = g;
          g = f;
          f = e;
          e = add(d, t1);
          d = c;
          c = b;
          b = a;
          a = add(t1, t2);
        }
        H[0] = add(H[0], a);
        H[1] = add(H[1], b);
        H[2] = add(H[2], c);
        H[3] = add(H[3], d);
        H[4] = add(H[4], e);
        H[5] = add(H[5], f);
        H[6] = add(H[6], g);
        H[7] = add(H[7], h);
      }
      return I.hash(H[0]) ^ I.hash(H[7]);
    };
  },

  // SplitMix64: add, xor, shift_right_unsigned and two multiplications
  splitmix: (I) => {
    const golden = k(I, 0x9e3779b9, 0x7f4a7c15);
    const m1 = k(I, 0xbf58476d, 0x1ce4e5b9);
    const m2 = k(I, 0x94d049bb, 0x133111eb);
    const { add, xor, mul, shift_right_unsigned: shr } = I;
    return (n) => {
      let state = I.of_int32(42);
      let acc = I.of_int32(0);
      for (let i = 0; i < n; i++) {
        state = add(state, golden);
        let z = state;
        z = mul(xor(z, shr(z, 30)), m1);
        z = mul(xor(z, shr(z, 27)), m2);
        acc = xor(acc, xor(z, shr(z, 31)));
      }
      return I.hash(acc);
    };
  },

  // FNV-1a over bytes: of_int32 (Int64.of_int), xor, mul by a constant
  fnv: (I) => {
    const prime = k(I, 0x00000100, 0x000001b3);
    const data = new Uint8Array(4096);
    for (let i = 0; i < data.length; i++) data[i] = (i * 131 + 7) & 0xff;
    const h0 = k(I, 0xcbf29ce4, 0x84222325);
    return (n) => {
      let h = h0;
      for (let i = 0; i < n; i++)
        h = I.mul(I.xor(h, I.of_int32(data[i & 4095])), prime);
      return I.hash(h);
    };
  },

  // A loop over an array of 1024 int64: sum, and count the elements
  // below a threshold (compare)
  sum: (I) => {
    const a = [];
    let x = I.of_int32(12345);
    const m = k(I, 0x5851f42d, 0x4c957f2d);
    for (let i = 0; i < 1024; i++) {
      x = I.add(I.mul(x, m), I.of_int32(1442695));
      a.push(x);
    }
    const t = k(I, 0x10000000, 0);
    return (n) => {
      let s = I.of_int32(0);
      let c = 0;
      for (let i = 0; i < n; i++) {
        const v = a[i & 1023];
        s = I.add(s, v);
        if (I.compare(v, t) < 0) c++;
      }
      return I.hash(s) ^ c;
    };
  },

  // Updating an array of 64k int64 in place: the new objects replace old
  // ones, which stresses the garbage collector
  update: (I) => {
    const a0 = [];
    for (let i = 0; i < 65536; i++)
      a0.push(I.create_lo_hi(Math.imul(i, 0x9e3779b9), i));
    const d = k(I, 0x00000001, 0x80000001);
    return (n) => {
      const a = a0.slice();
      for (let i = 0; i < n; i++) {
        const j = (i * 40503) & 65535;
        a[j] = I.add(a[j], d);
      }
      return I.hash(a[n & 65535]);
    };
  },

  // Conversions between pairs of 32-bit integers and int64 (bigarrays of
  // int64, caml_lxm_next), and Int64.to_int / Int64.to_float
  conv: (I) => {
    const src = new Int32Array(2048);
    for (let i = 0; i < 2048; i++) src[i] = Math.imul(i, 0x9e3779b9);
    const dst = new Int32Array(2048);
    return (n) => {
      let acc = 0;
      let f = 0;
      for (let i = 0; i < n; i++) {
        const j = (i & 1023) * 2;
        const v = I.create_lo_hi(src[j], src[j + 1]);
        dst[j] = I.lo32(v);
        dst[j + 1] = I.hi32(v);
        acc = (acc + I.to_int32(v)) | 0;
        f += I.to_float(v);
      }
      return acc ^ (f % 1000);
    };
  },

  // Bytes.get_int64_le / Bytes.set_int64_le
  bytes: (I) => {
    const b0 = new Uint8Array(4096);
    for (let i = 0; i < b0.length; i++) b0[i] = (i * 7 + 3) & 0xff;
    const b = new Uint8Array(4096);
    const c = k(I, 0x01234567, 0x89abcdef);
    return (n) => {
      b.set(b0);
      for (let i = 0; i < n; i++) {
        const j = (i * 8) & 4088;
        I.set64(b, (j + 8) & 4088, I.xor(I.get64(b, j), c));
      }
      return b[n & 4095] | (b[(n + 1) & 4095] << 8);
    };
  },

  // Int64.div and Int64.rem, by a small and by a large divisor, and
  // Int64.to_string
  div: (I) => {
    const a = [];
    let x = I.of_int32(1);
    const m = k(I, 0x5851f42d, 0x4c957f2d);
    for (let i = 0; i < 1024; i++) {
      x = I.add(I.mul(x, m), I.of_int32(1442695));
      a.push(x);
    }
    const small = I.of_int32(1000003);
    const large = k(I, 0x00012345, 0x6789abcd);
    return (n) => {
      let acc = 0;
      for (let i = 0; i < n; i++) {
        const v = a[i & 1023];
        acc ^= I.hash(I.div(v, small)) ^ I.hash(I.mod(v, large));
      }
      return acc;
    };
  },
  to_string: (I) => {
    const a = [];
    let x = I.of_int32(1);
    const m = k(I, 0x5851f42d, 0x4c957f2d);
    for (let i = 0; i < 1024; i++) {
      x = I.add(I.mul(x, m), I.of_int32(1442695));
      a.push(x);
    }
    return (n) => {
      let acc = 0;
      for (let i = 0; i < n; i++) acc += I.digits(a[i & 1023]).length;
      return acc;
    };
  },

  // Allocating int64 from pairs of 32-bit integers (create_lo_hi), then
  // reading them: with [small], both halves are in [-2^29, 2^29), and are
  // small integers on all engines; with [large], they are arbitrary 32-bit
  // integers
  small: (I) => fields(I, 1 << 29),
  large: (I) => fields(I, 0),

  // Polymorphic hash and compare (Hashtbl.hash, compare) of values that
  // contain int64, as in runtime/js/hash.js and compare.js: the access to
  // caml_custom also sees bigarray-like objects, which have their own
  // caml_custom field, blocks and numbers
  poly: (I) => {
    class Ba {
      constructor(n) {
        this.data = new Int32Array(n);
        this.caml_custom = "_bigarr02";
      }
    }
    const ops = {
      _j: { compare: I.compare, hash: I.hash },
      _bigarr02: {
        compare: (a, b) => a.data.length - b.data.length,
        hash: (a) => a.data.length,
      },
    };
    function tag(a) {
      if (typeof a === "number") return 1000;
      if (Array.isArray(a)) return a[0];
      if (a?.caml_custom) return 1255;
      return 1001;
    }
    function compare(a, b) {
      const ta = tag(a),
        tb = tag(b);
      if (ta !== tb) return ta < tb ? -1 : 1;
      if (ta === 1000) return a < b ? -1 : a > b ? 1 : 0;
      if (ta === 1255) {
        if (a.caml_custom !== b.caml_custom)
          return a.caml_custom < b.caml_custom ? -1 : 1;
        return ops[a.caml_custom].compare(a, b);
      }
      if (a.length !== b.length) return a.length < b.length ? -1 : 1;
      for (let i = 1; i < a.length; i++) {
        const c = compare(a[i], b[i]);
        if (c !== 0) return c;
      }
      return 0;
    }
    const queue = [];
    function hash(v0) {
      let h = 0;
      let rd = 0,
        wr = 1;
      queue[0] = v0;
      while (rd < wr) {
        const v = queue[rd++];
        if (v?.caml_custom) {
          const o = ops[v.caml_custom];
          if (o?.hash) h = Math.imul(h ^ o.hash(v), 0x01000193);
        } else if (Array.isArray(v)) {
          h = Math.imul(h ^ v[0], 0x01000193);
          for (let i = 1; i < v.length; i++) queue[wr++] = v[i];
        } else if (typeof v === "number") h = Math.imul(h ^ v, 0x01000193);
      }
      return h;
    }
    const keys = [];
    for (let i = 0; i < 1024; i++) {
      const x = I.create_lo_hi(Math.imul(i >> 1, 0x9e3779b9), i >> 3);
      keys.push(
        i % 4 === 3
          ? [0, new Ba(i & 7), x]
          : [0, x, [0, I.of_int32(i & 15), i & 3], i >> 2],
      );
    }
    return (n) => {
      let acc = 0;
      for (let i = 0; i < n; i++) {
        const a = keys[i & 1023],
          b = keys[(i + 1) & 1023];
        acc = (acc + hash(a) + compare(a, b)) | 0;
      }
      return acc;
    };
  },
};

const ITERS = {
  sha512: 2e3,
  splitmix: 1e6,
  fnv: 1e6,
  sum: 2e6,
  update: 1e6,
  conv: 1e6,
  bytes: 1e6,
  div: 2e5,
  to_string: 1e5,
  poly: 2e5,
  small: 1e6,
  large: 1e6,
};

const ALL = [];
for (const kname of Object.keys(kernels))
  for (const rname of Object.keys(REPRS)) ALL.push(`${kname}-${rname}`);

// Run each kernel with every representation, for a fixed number of
// iterations, and compare the checksums
function check(out) {
  let ok = true;
  for (const kname of Object.keys(kernels)) {
    const n = ITERS[kname] / 10;
    const results = Object.keys(REPRS).map(
      (rname) => `${rname}=${kernels[kname](REPRS[rname]())(n)}`,
    );
    const same =
      new Set(results.map((r) => r.replace(/^[a-z]+=/, ""))).size === 1;
    if (!same) ok = false;
    out(`${same ? "ok      " : "MISMATCH"} ${kname} ${results.join(" ")}`);
  }
  return ok;
}

function make(name) {
  const m = /^(.*)-([a-z]+)$/.exec(name || "");
  if (!m || !kernels[m[1]] || !REPRS[m[2]])
    throw new Error(`unknown variant ${name}`);
  return kernels[m[1]](REPRS[m[2]]());
}

if (typeof require === "function" && typeof module === "object") {
  if (process.argv[2] === "check") process.exit(check(console.log) ? 0 : 1);
  const { main } = require("../common.js");
  let names;
  if (process.argv[2] !== undefined) names = [process.argv[2]];
  else if (process.env.VARIANTS) names = process.env.VARIANTS.split(",");
  else names = ALL;
  main(
    names.map((name) => ({
      name,
      iters: ITERS[name.replace(/-[a-z]+$/, "")],
      make: () => make(name),
    })),
    __filename,
  );
} else {
  const g = globalThis;
  const out = typeof g.print === "function" ? g.print : console.log;
  const now =
    typeof performance === "object"
      ? () => performance.now()
      : () => Date.now();
  const args = typeof g.scriptArgs === "object" ? g.scriptArgs : g.arguments;
  const name = args[0]?.endsWith(".js") ? args[1] : args[0];
  if (name === "check") check(out);
  else {
    const run = make(name);
    // Calibrate a round lasting about 50 ms, warm up, take the median of 10
    let iters = 1000;
    for (;;) {
      const t = now();
      run(iters);
      if (now() - t > 50) break;
      iters *= 2;
    }
    const t0 = now();
    let check;
    while (now() - t0 < 300) check = run(iters);
    const r = [];
    for (let i = 0; i < 10; i++) {
      const t = now();
      check = run(iters);
      r.push(((now() - t) * 1e6) / iters);
    }
    r.sort((a, b) => a - b);
    out(`${name} ${((r[4] + r[5]) / 2).toFixed(2)} ${check}`);
  }
}
