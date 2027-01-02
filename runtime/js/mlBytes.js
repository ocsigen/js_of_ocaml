// Js_of_ocaml runtime support
// http://www.ocsigen.org/js_of_ocaml/
// Copyright (C) 2010-2014 Jérôme Vouillon
// Laboratoire PPS - CNRS Université Paris Diderot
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

// An OCaml string is an object with three fields:
// - tag 't'
// - length 'l'
// - contents 'c'
//
// The contents of the string can be either a JavaScript array or
// a JavaScript string. The length of this string can be less than the
// length of the OCaml string. In this case, remaining bytes are
// assumed to be zeroes. Arrays are mutable but consumes more memory
// than strings. A common pattern is to start from an empty string and
// progressively fill it from the start. Partial strings makes it
// possible to implement this efficiently.
//
// When converting to and from UTF-16, we keep track of whether the
// string is composed only of ASCII characters (in which case, no
// conversion needs to be performed) or not.
//
// The string tag can thus take the following values:
//   full string     BYTE | UNKNOWN:      0
//                   BYTE | ASCII:        9
//                   BYTE | NOT_ASCII:    8
//   string prefix   PARTIAL:             2
//   array           ARRAY:               4
//
// One can use bit masking to discriminate these different cases:
//   known_encoding(x) = x&8
//   is_ascii(x) =       x&1
//   kind(x) =           x&6

//Provides: caml_str_repeat
function caml_str_repeat(n, s) {
  return s.repeat(n);
}

//Provides: caml_subarray_to_jsbytes
//Weakdef
// Pre ECMAScript 5, [apply] would not support array-like object.
// In such setup, Typed_array would be implemented as polyfill, and [f.apply] would
// fail here. Mark the primitive as Weakdef, so that people can override it easily.
function caml_subarray_to_jsbytes(a, i, len) {
  var f = String.fromCharCode;
  if (i === 0 && len <= 4096 && len === a.length) return f.apply(null, a);
  var s = "";
  for (; 0 < len; i += 1024, len -= 1024)
    s += f.apply(null, a.slice(i, i + Math.min(len, 1024)));
  return s;
}

//Provides: caml_sub_uint8_array_to_jsbytes
//Weakdef
// Pre ECMAScript 5, [apply] would not support array-like object.
// In such setup, Typed_array would be implemented as polyfill, and [f.apply] would
// fail here. Mark the primitive as Weakdef, so that people can override it easily.
function caml_sub_uint8_array_to_jsbytes(a, i, len) {
  var f = String.fromCharCode;
  if (i === 0 && len <= 4096 && len === a.length) return f.apply(null, a);
  var s = "";
  for (; 0 < len; i += 1024, len -= 1024)
    s += f.apply(null, a.subarray(i, i + Math.min(len, 1024)));
  return s;
}

//Provides: jsoo_is_ascii
function jsoo_is_ascii(s) {
  // The regular expression gets better at around this point for all browsers
  if (s.length < 24) {
    // Spidermonkey gets much slower when s.length >= 24 (on 64 bit archs)
    for (var i = 0; i < s.length; i++) if (s.charCodeAt(i) > 127) return false;
    return true;
  }
  // biome-ignore lint/suspicious/noControlCharactersInRegex: expected
  else return !/[^\x00-\x7f]/.test(s);
}

//Provides: caml_bytes_unsafe_get mutable
function caml_bytes_unsafe_get(s, i) {
  switch (s.t & 6) {
    case 0 /* BYTES */:
      return s.c.charCodeAt(i);
    case 2 /* PARTIAL */:
      if (i >= s.c.length) return 0;
      return s.c.charCodeAt(i);
    case 4 /* ARRAY */:
      return s.c[i];
  }
}

//Provides: caml_bytes_unsafe_set
//Requires: caml_convert_bytes_to_array
function caml_bytes_unsafe_set(s, i, c) {
  // The OCaml compiler uses Char.unsafe_chr on integers larger than 255!
  c &= 0xff;
  if (s.t !== 4 /* ARRAY */) {
    if (i === s.c.length) {
      s.c += String.fromCharCode(c);
      if (i + 1 === s.l) s.t = 0; /*BYTES | UNKNOWN*/
      return 0;
    }
    caml_convert_bytes_to_array(s);
  }
  s.c[i] = c;
  return 0;
}

//Provides: caml_string_bound_error
//Requires: caml_invalid_argument
function caml_string_bound_error() {
  caml_invalid_argument("index out of bounds");
}

//Provides: caml_bytes_bound_error
//Requires: caml_invalid_argument
function caml_bytes_bound_error() {
  caml_invalid_argument("index out of bounds");
}

//Provides: caml_string_get
//Requires: caml_string_bound_error, caml_string_unsafe_get
//Requires: caml_ml_string_length
function caml_string_get(s, i) {
  if (i >>> 0 >= caml_ml_string_length(s)) caml_string_bound_error();
  return caml_string_unsafe_get(s, i);
}

//Provides: caml_string_geti8
//Requires: caml_string_unsafe_get, caml_string_bound_error
//Requires: caml_ml_string_length
//Version: >= 5.2
//If: oxcaml
function caml_string_geti8(s, i) {
  if (i >>> 0 >= caml_ml_string_length(s)) caml_string_bound_error();
  return (caml_string_unsafe_get(s, i) << 24) >> 24;
}

//Provides: caml_bytes_geti8
//Requires: caml_bytes_unsafe_get, caml_bytes_bound_error
//Version: >= 5.2
//If: oxcaml
function caml_bytes_geti8(s, i) {
  if (i >>> 0 >= s.l) caml_bytes_bound_error();
  return (caml_bytes_unsafe_get(s, i) << 24) >> 24;
}

//Provides: caml_string_geti16
//Requires: caml_string_get16
//Version: >= 5.2
//If: oxcaml
function caml_string_geti16(s, i) {
  return (caml_string_get16(s, i) << 16) >> 16;
}

//Provides: caml_bytes_geti16
//Requires: caml_bytes_get16
//Version: >= 5.2
//If: oxcaml
function caml_bytes_geti16(s, i) {
  return (caml_bytes_get16(s, i) << 16) >> 16;
}

//Provides: caml_string_get16
//Requires: caml_string_bound_error
//Requires: caml_ml_string_length
//Requires: caml_string_get16u
function caml_string_get16(s, i) {
  if (i >>> 0 >= caml_ml_string_length(s) - 1) caml_string_bound_error();
  return caml_string_get16u(s, i);
}

//Provides: caml_string_get16u
//Requires: caml_string_unsafe_get
function caml_string_get16u(s, i) {
  var b1 = caml_string_unsafe_get(s, i),
    b2 = caml_string_unsafe_get(s, i + 1);
  return (b2 << 8) | b1;
}

//Provides: caml_bytes_get16
//Requires: caml_bytes_bound_error
//Requires: caml_bytes_get16u
function caml_bytes_get16(s, i) {
  if (i >>> 0 >= s.l - 1) caml_bytes_bound_error();
  return caml_bytes_get16u(s, i);
}

//Provides: caml_bytes_get16u
//Requires: caml_bytes_unsafe_get
function caml_bytes_get16u(s, i) {
  if (s.t === 4 /* ARRAY */) {
    var a = s.c;
    return a[i] | (a[i + 1] << 8);
  }
  var b1 = caml_bytes_unsafe_get(s, i),
    b2 = caml_bytes_unsafe_get(s, i + 1);
  return (b2 << 8) | b1;
}

//Provides: caml_string_get32
//Requires: caml_string_bound_error
//Requires: caml_ml_string_length
//Requires: caml_string_get32u
function caml_string_get32(s, i) {
  if (i >>> 0 >= caml_ml_string_length(s) - 3) caml_string_bound_error();
  return caml_string_get32u(s, i);
}

//Provides: caml_string_get32u
//Requires: caml_string_unsafe_get
function caml_string_get32u(s, i) {
  var b1 = caml_string_unsafe_get(s, i),
    b2 = caml_string_unsafe_get(s, i + 1),
    b3 = caml_string_unsafe_get(s, i + 2),
    b4 = caml_string_unsafe_get(s, i + 3);
  return (b4 << 24) | (b3 << 16) | (b2 << 8) | b1;
}

//Provides: caml_bytes_get32
//Requires: caml_bytes_bound_error
//Requires: caml_bytes_get32u
function caml_bytes_get32(s, i) {
  if (i >>> 0 >= s.l - 3) caml_bytes_bound_error();
  return caml_bytes_get32u(s, i);
}

//Provides: caml_bytes_get32u
//Requires: caml_bytes_unsafe_get
function caml_bytes_get32u(s, i) {
  if (s.t === 4 /* ARRAY */) {
    var a = s.c;
    return a[i] | (a[i + 1] << 8) | (a[i + 2] << 16) | (a[i + 3] << 24);
  }
  var b1 = caml_bytes_unsafe_get(s, i),
    b2 = caml_bytes_unsafe_get(s, i + 1),
    b3 = caml_bytes_unsafe_get(s, i + 2),
    b4 = caml_bytes_unsafe_get(s, i + 3);
  return (b4 << 24) | (b3 << 16) | (b2 << 8) | b1;
}

//Provides: caml_string_get64
//Requires: caml_string_bound_error
//Requires: caml_ml_string_length
//Requires: caml_string_get64u
function caml_string_get64(s, i) {
  if (i >>> 0 >= caml_ml_string_length(s) - 7) caml_string_bound_error();
  return caml_string_get64u(s, i);
}

//Provides: caml_string_get64u
//Requires: caml_string_unsafe_get
//Requires: caml_int64_of_bytes
function caml_string_get64u(s, i) {
  var a = new Array(8);
  for (var j = 0; j < 8; j++) {
    a[7 - j] = caml_string_unsafe_get(s, i + j);
  }
  return caml_int64_of_bytes(a);
}

//Provides: caml_bytes_get64
//Requires: caml_bytes_bound_error
//Requires: caml_bytes_get64u
function caml_bytes_get64(s, i) {
  if (i >>> 0 >= s.l - 7) caml_bytes_bound_error();
  return caml_bytes_get64u(s, i);
}

//Provides: caml_bytes_get64u
//Requires: caml_bytes_unsafe_get
//Requires: caml_int64_of_bytes, MlInt64
function caml_bytes_get64u(s, i) {
  if (s.t === 4 /* ARRAY */) {
    var b = s.c;
    return new MlInt64(
      b[i] | (b[i + 1] << 8) | (b[i + 2] << 16),
      b[i + 3] | (b[i + 4] << 8) | (b[i + 5] << 16),
      b[i + 6] | (b[i + 7] << 8),
    );
  }
  var a = new Array(8);
  for (var j = 0; j < 8; j++) {
    a[7 - j] = caml_bytes_unsafe_get(s, i + j);
  }
  return caml_int64_of_bytes(a);
}

//Provides: caml_bytes_get
//Requires: caml_bytes_bound_error, caml_bytes_unsafe_get
function caml_bytes_get(s, i) {
  if (i >>> 0 >= s.l) caml_bytes_bound_error();
  return caml_bytes_unsafe_get(s, i);
}

//Provides: caml_string_set
//Requires: caml_failwith
//If: js-string
function caml_string_set(_s, _i, _c) {
  caml_failwith("caml_string_set");
}

//Provides: caml_string_set
//Requires: caml_string_unsafe_set, caml_string_bound_error
//If: !js-string
function caml_string_set(s, i, c) {
  if (i >>> 0 >= s.l) caml_string_bound_error();
  return caml_string_unsafe_set(s, i, c);
}

//Provides: caml_bytes_set8
//Requires: caml_bytes_bound_error, caml_bytes_unsafe_set
//Version: >= 5.2
//If: oxcaml
function caml_bytes_set8(s, i, i8) {
  if (i >>> 0 >= s.l) caml_bytes_bound_error();
  var b1 = 0xff & i8;
  caml_bytes_unsafe_set(s, i + 0, b1);
  return 0;
}

//Provides: caml_bytes_set16
//Requires: caml_bytes_bound_error
//Requires: caml_bytes_set16u
function caml_bytes_set16(s, i, i16) {
  if (i >>> 0 >= s.l - 1) caml_bytes_bound_error();
  return caml_bytes_set16u(s, i, i16);
}

// Multi-byte writes switch to the array representation right away: the
// string representation only pays off for buffers filled sequentially
// and never read back, while appending to it is slow for buffers that
// are also read, such as the scratch buffers of hash functions.

//Provides: caml_bytes_set16u
//Requires: caml_convert_bytes_to_array
function caml_bytes_set16u(s, i, i16) {
  if (s.t !== 4 /* ARRAY */) caml_convert_bytes_to_array(s);
  var a = s.c;
  a[i] = i16;
  a[i + 1] = i16 >> 8;
  return 0;
}

//Provides: caml_bytes_set32
//Requires: caml_bytes_bound_error
//Requires: caml_bytes_set32u
function caml_bytes_set32(s, i, i32) {
  if (i >>> 0 >= s.l - 3) caml_bytes_bound_error();
  return caml_bytes_set32u(s, i, i32);
}

//Provides: caml_bytes_set32u
//Requires: caml_convert_bytes_to_array
function caml_bytes_set32u(s, i, i32) {
  if (s.t !== 4 /* ARRAY */) caml_convert_bytes_to_array(s);
  var a = s.c;
  a[i] = i32;
  a[i + 1] = i32 >> 8;
  a[i + 2] = i32 >> 16;
  a[i + 3] = i32 >> 24;
  return 0;
}

//Provides: caml_bytes_set64
//Requires: caml_bytes_bound_error
//Requires: caml_bytes_set64u
function caml_bytes_set64(s, i, i64) {
  if (i >>> 0 >= s.l - 7) caml_bytes_bound_error();
  return caml_bytes_set64u(s, i, i64);
}

//Provides: caml_bytes_set64u
//Requires: caml_convert_bytes_to_array
function caml_bytes_set64u(s, i, i64) {
  if (s.t !== 4 /* ARRAY */) caml_convert_bytes_to_array(s);
  var a = s.c,
    lo = i64.lo,
    mi = i64.mi,
    hi = i64.hi;
  a[i] = lo;
  a[i + 1] = lo >> 8;
  a[i + 2] = lo >> 16;
  a[i + 3] = mi;
  a[i + 4] = mi >> 8;
  a[i + 5] = mi >> 16;
  a[i + 6] = hi;
  a[i + 7] = hi >> 8;
  return 0;
}

//Provides: caml_bytes_set
//Requires: caml_bytes_bound_error, caml_bytes_unsafe_set
function caml_bytes_set(s, i, c) {
  if (i >>> 0 >= s.l) caml_bytes_bound_error();
  return caml_bytes_unsafe_set(s, i, c);
}

//Provides: jsoo_text_encoder_fallback
// Small UTF-8 encoder used when the host doesn't provide TextEncoder
// (e.g. QuickJS). WHATWG-compatible: lone UTF-16 surrogates become the
// UTF-8 encoding of U+FFFD.
var jsoo_text_encoder_fallback = {
  encode: (s) => {
    var len = s.length;
    var n = 0;
    for (var i = 0; i < len; i++) {
      var c = s.charCodeAt(i);
      if (c < 0x80) n += 1;
      else if (c < 0x800) n += 2;
      else if (c < 0xd800 || c >= 0xe000) n += 3;
      else if (c < 0xdc00 && i + 1 < len) {
        var c2 = s.charCodeAt(i + 1);
        if (c2 >= 0xdc00 && c2 < 0xe000) {
          n += 4;
          i++;
        } else n += 3; /* lone high surrogate -> U+FFFD */
      } else n += 3; /* lone low surrogate or trailing high -> U+FFFD */
    }
    var bytes = new Uint8Array(n);
    var j = 0;
    for (var i = 0; i < len; i++) {
      var c = s.charCodeAt(i);
      if (c < 0x80) {
        bytes[j++] = c;
      } else if (c < 0x800) {
        bytes[j++] = 0xc0 | (c >> 6);
        bytes[j++] = 0x80 | (c & 0x3f);
      } else if (c < 0xd800 || c >= 0xe000) {
        bytes[j++] = 0xe0 | (c >> 12);
        bytes[j++] = 0x80 | ((c >> 6) & 0x3f);
        bytes[j++] = 0x80 | (c & 0x3f);
      } else if (c < 0xdc00 && i + 1 < len) {
        var c2 = s.charCodeAt(i + 1);
        if (c2 >= 0xdc00 && c2 < 0xe000) {
          var cp = 0x10000 + ((c & 0x3ff) << 10) + (c2 & 0x3ff);
          bytes[j++] = 0xf0 | (cp >> 18);
          bytes[j++] = 0x80 | ((cp >> 12) & 0x3f);
          bytes[j++] = 0x80 | ((cp >> 6) & 0x3f);
          bytes[j++] = 0x80 | (cp & 0x3f);
          i++;
        } else {
          /* lone high surrogate */
          bytes[j++] = 0xef;
          bytes[j++] = 0xbf;
          bytes[j++] = 0xbd;
        }
      } else {
        /* lone low surrogate or trailing high surrogate */
        bytes[j++] = 0xef;
        bytes[j++] = 0xbf;
        bytes[j++] = 0xbd;
      }
    }
    return bytes;
  },
};

//Provides: jsoo_text_encoder
//Requires: jsoo_text_encoder_fallback
var jsoo_text_encoder =
  typeof TextEncoder !== "undefined"
    ? new TextEncoder()
    : jsoo_text_encoder_fallback;

//Provides: jsoo_text_decoder_fallback
// Small UTF-8 decoder used when the host doesn't provide TextDecoder
// (e.g. QuickJS). Default-only (utf-8, fatal=false) and implements the
// WHATWG substitution-of-maximal-subpart rule: an invalid sequence is
// replaced by a single U+FFFD that consumes the longest prefix that
// could have started a valid sequence (1 byte if no valid prefix).
var jsoo_text_decoder_fallback = {
  decode: (a) => {
    var len = a.length;
    var s = "";
    var i = 0;
    var REPL = 0xfffd;
    var cont = (b) => (b & 0xc0) === 0x80;
    while (i < len) {
      var b1 = a[i++];
      var cp;
      if (b1 < 0x80) {
        cp = b1;
      } else if (b1 < 0xc2 || b1 > 0xf4) {
        // 0x80..0xbf: stray continuation; 0xc0/0xc1: overlong;
        // 0xf5..0xff: out of Unicode range. None start a sequence.
        cp = REPL;
      } else if (b1 < 0xe0) {
        if (i < len && cont(a[i])) cp = ((b1 & 0x1f) << 6) | (a[i++] & 0x3f);
        else cp = REPL;
      } else if (b1 < 0xf0) {
        // Reject UTF-16 surrogates and non-shortest encodings.
        var lo = b1 === 0xe0 ? 0xa0 : 0x80;
        var hi = b1 === 0xed ? 0x9f : 0xbf;
        var b2 = i < len ? a[i] : -1;
        if (b2 < lo || b2 > hi) cp = REPL;
        else if (i + 1 < len && cont(a[i + 1])) {
          cp = ((b1 & 0x0f) << 12) | ((b2 & 0x3f) << 6) | (a[i + 1] & 0x3f);
          i += 2;
        } else {
          /* valid 2-byte prefix, but third byte missing or invalid */
          cp = REPL;
          i += 1;
        }
      } else {
        var lo = b1 === 0xf0 ? 0x90 : 0x80;
        var hi = b1 === 0xf4 ? 0x8f : 0xbf;
        var b2 = i < len ? a[i] : -1;
        if (b2 < lo || b2 > hi) cp = REPL;
        else if (i + 1 < len && cont(a[i + 1])) {
          if (i + 2 < len && cont(a[i + 2])) {
            cp =
              ((b1 & 0x07) << 18) |
              ((b2 & 0x3f) << 12) |
              ((a[i + 1] & 0x3f) << 6) |
              (a[i + 2] & 0x3f);
            i += 3;
          } else {
            /* valid 3-byte prefix, fourth byte missing or invalid */
            cp = REPL;
            i += 2;
          }
        } else {
          /* valid 2-byte prefix, third byte missing or invalid */
          cp = REPL;
          i += 1;
        }
      }
      if (cp <= 0xffff) s += String.fromCharCode(cp);
      else {
        cp -= 0x10000;
        s += String.fromCharCode(0xd800 | (cp >> 10), 0xdc00 | (cp & 0x3ff));
      }
    }
    return s;
  },
};

//Provides: jsoo_text_decoder
//Requires: jsoo_text_decoder_fallback
var jsoo_text_decoder =
  typeof TextDecoder !== "undefined"
    ? new TextDecoder("utf-8", { ignoreBOM: true })
    : jsoo_text_decoder_fallback;

//Provides: caml_check_string_length
//Requires: caml_raise_out_of_memory
// The length of a string is an OCaml integer, hence less than 2^31; the
// compiler relies on it (see the integer range analysis). This has to be
// checked when making a string out of a typed array, whose length is not
// limited this way.
function caml_check_string_length(len) {
  if (len > 0x7fffffff) caml_raise_out_of_memory();
}

//Provides: caml_bytes_of_utf16_jsstring
//Requires: MlBytes, jsoo_text_encoder, caml_check_string_length
//Requires: jsoo_is_ascii
function caml_bytes_of_utf16_jsstring(s) {
  if (jsoo_is_ascii(s)) {
    return new MlBytes(9, s, s.length);
  } else {
    var a = jsoo_text_encoder.encode(s);
    caml_check_string_length(a.length);
    return new MlBytes(4, a, a.length);
  }
}

//Provides: MlBytes
//Requires: caml_convert_string_to_bytes, jsoo_is_ascii
//Requires: caml_uint8_array_of_bytes
//Requires: jsoo_text_decoder
class MlBytes {
  constructor(tag, contents, length) {
    this.t = tag;
    this.c = contents;
    this.l = length;
  }

  toString() {
    switch (this.t) {
      case 9: /*BYTES | ASCII*/
      case 8 /*BYTES | NOT_ASCII*/:
        return this.c;
      case 4: /* ARRAY */
      // biome-ignore lint/suspicious/noFallthroughSwitchClause: falls through
      case 2 /* PARTIAL */:
        caml_convert_string_to_bytes(this);
      // falls through
      case 0 /*BYTES | UNKNOWN*/:
        if (jsoo_is_ascii(this.c)) this.t = 9; /*BYTES | ASCII*/
        else this.t = 8; /*BYTES | NOT_ASCII*/
        return this.c;
    }
  }

  toUtf16() {
    if (this.t === 9) return this.c;
    var a = caml_uint8_array_of_bytes(this);
    return jsoo_text_decoder.decode(a);
  }

  slice() {
    var content = this.t === 4 ? this.c.slice() : this.c;
    return new MlBytes(this.t, content, this.l);
  }
}

//Provides: caml_convert_string_to_bytes
//Requires: caml_str_repeat, caml_sub_uint8_array_to_jsbytes
function caml_convert_string_to_bytes(s) {
  /* Assumes not BYTES */
  if (s.t === 2 /* PARTIAL */) s.c += caml_str_repeat(s.l - s.c.length, "\0");
  else s.c = caml_sub_uint8_array_to_jsbytes(s.c, 0, s.c.length);
  s.t = 0; /*BYTES | UNKNOWN*/
}

//Provides: caml_convert_bytes_to_array
function caml_convert_bytes_to_array(s) {
  /* Assumes not ARRAY */
  var a = new Uint8Array(s.l);
  var b = s.c,
    l = b.length,
    i = 0;
  for (; i < l; i++) a[i] = b.charCodeAt(i);
  for (l = s.l; i < l; i++) a[i] = 0;
  s.c = a;
  s.t = 4; /* ARRAY */
  return a;
}

//Provides: caml_uint8_array_of_bytes mutable
//Requires: caml_convert_bytes_to_array
function caml_uint8_array_of_bytes(s) {
  if (s.t !== 4 /* ARRAY */) caml_convert_bytes_to_array(s);
  return s.c;
}

//Provides: caml_uint8_array_of_string mutable
//Requires: caml_ml_string_length, caml_string_unsafe_get
function caml_uint8_array_of_string(s) {
  var l = caml_ml_string_length(s);
  var a = new Uint8Array(l);
  var i = 0;
  for (; i < l; i++) a[i] = caml_string_unsafe_get(s, i);
  return a;
}

//Provides: caml_create_string const
//Requires: MlBytes, caml_invalid_argument
//If: !js-string
function caml_create_string(len) {
  if (len < 0 || len > 0x7fffffff) caml_invalid_argument("String.create");
  return new MlBytes(len ? 2 : 9, "", len);
}

//Provides: caml_create_string const
//Requires: caml_invalid_argument
//If: js-string
function caml_create_string(_len) {
  caml_invalid_argument("String.create");
}

//Provides: caml_create_bytes const
//Requires: MlBytes,caml_invalid_argument
//Alias: caml_create_local_bytes
function caml_create_bytes(len) {
  // [len] may come from a JavaScript number (a [byteLength] for instance)
  if (len < 0 || len > 0x7fffffff) caml_invalid_argument("Bytes.create");
  return new MlBytes(len ? 2 : 9, "", len);
}

//Provides: caml_string_of_array
//Requires: caml_subarray_to_jsbytes, caml_string_of_jsbytes
function caml_string_of_array(a) {
  return caml_string_of_jsbytes(caml_subarray_to_jsbytes(a, 0, a.length));
}

//Provides: caml_string_of_uint8_array
//Requires: caml_sub_uint8_array_to_jsbytes, caml_invalid_argument
//If: js-string
function caml_string_of_uint8_array(a) {
  if (!(a instanceof Uint8Array))
    caml_invalid_argument("Typed_array.String.of_uint8Array");
  return caml_sub_uint8_array_to_jsbytes(a, 0, a.length);
}

//Provides: caml_string_of_uint8_array
//Requires: caml_bytes_of_uint8_array
//If: !js-string
function caml_string_of_uint8_array(a) {
  return caml_bytes_of_uint8_array(a.slice());
}

//Provides: caml_bytes_of_array
//Requires: MlBytes, caml_check_string_length
function caml_bytes_of_array(a) {
  if (!(a instanceof Uint8Array)) {
    a = new Uint8Array(a);
  }
  caml_check_string_length(a.length);
  return new MlBytes(4, a, a.length);
}

//Provides: caml_bytes_of_uint8_array
//Requires: MlBytes, caml_invalid_argument, caml_check_string_length
function caml_bytes_of_uint8_array(a) {
  // The array representation must be a Uint8Array
  if (!(a instanceof Uint8Array))
    caml_invalid_argument("Typed_array.Bytes.of_uint8Array");
  caml_check_string_length(a.length);
  return new MlBytes(4, a, a.length);
}

//Provides: caml_bytes_compare mutable
//Requires: caml_convert_string_to_bytes
function caml_bytes_compare(s1, s2) {
  s1.t & 6 && caml_convert_string_to_bytes(s1);
  s2.t & 6 && caml_convert_string_to_bytes(s2);
  return s1.c < s2.c ? -1 : s1.c > s2.c ? 1 : 0;
}

//Provides: caml_bytes_equal mutable (const, const)
//Requires: caml_convert_string_to_bytes
function caml_bytes_equal(s1, s2) {
  if (s1 === s2) return 1;
  s1.t & 6 && caml_convert_string_to_bytes(s1);
  s2.t & 6 && caml_convert_string_to_bytes(s2);
  return s1.c === s2.c ? 1 : 0;
}

//Provides: caml_string_notequal mutable (const, const)
//Requires: caml_string_equal
function caml_string_notequal(s1, s2) {
  return 1 - caml_string_equal(s1, s2);
}

//Provides: caml_bytes_notequal mutable (const, const)
//Requires: caml_bytes_equal
function caml_bytes_notequal(s1, s2) {
  return 1 - caml_bytes_equal(s1, s2);
}

//Provides: caml_bytes_lessequal mutable
//Requires: caml_convert_string_to_bytes
function caml_bytes_lessequal(s1, s2) {
  s1.t & 6 && caml_convert_string_to_bytes(s1);
  s2.t & 6 && caml_convert_string_to_bytes(s2);
  return s1.c <= s2.c ? 1 : 0;
}

//Provides: caml_bytes_lessthan mutable
//Requires: caml_convert_string_to_bytes
function caml_bytes_lessthan(s1, s2) {
  s1.t & 6 && caml_convert_string_to_bytes(s1);
  s2.t & 6 && caml_convert_string_to_bytes(s2);
  return s1.c < s2.c ? 1 : 0;
}

//Provides: caml_string_greaterequal
//Requires: caml_string_lessequal
function caml_string_greaterequal(s1, s2) {
  return caml_string_lessequal(s2, s1);
}
//Provides: caml_bytes_greaterequal
//Requires: caml_bytes_lessequal
function caml_bytes_greaterequal(s1, s2) {
  return caml_bytes_lessequal(s2, s1);
}

//Provides: caml_string_greaterthan
//Requires: caml_string_lessthan
function caml_string_greaterthan(s1, s2) {
  return caml_string_lessthan(s2, s1);
}

//Provides: caml_bytes_greaterthan
//Requires: caml_bytes_lessthan
function caml_bytes_greaterthan(s1, s2) {
  return caml_bytes_lessthan(s2, s1);
}

//Provides: caml_fill_bytes
//Requires: caml_str_repeat, caml_convert_bytes_to_array
//Alias: caml_fill_string
function caml_fill_bytes(s, i, l, c) {
  if (l > 0) {
    if (i === 0 && (l >= s.l || (s.t === 2 /* PARTIAL */ && l >= s.c.length))) {
      if (c === 0) {
        s.c = "";
        s.t = 2; /* PARTIAL */
      } else {
        s.c = caml_str_repeat(l, String.fromCharCode(c));
        s.t = l === s.l ? 0 /* BYTES | UNKNOWN */ : 2; /* PARTIAL */
      }
    } else {
      if (s.t !== 4 /* ARRAY */) caml_convert_bytes_to_array(s);
      for (l += i; i < l; i++) s.c[i] = c;
    }
  }
  return 0;
}

//Provides: caml_blit_bytes
//Requires: caml_sub_uint8_array_to_jsbytes, caml_convert_bytes_to_array
function caml_blit_bytes(s1, i1, s2, i2, len) {
  if (len === 0) return 0;
  if (
    i2 === 0 &&
    (len >= s2.l || (s2.t === 2 /* PARTIAL */ && len >= s2.c.length))
  ) {
    s2.c =
      s1.t === 4 /* ARRAY */
        ? caml_sub_uint8_array_to_jsbytes(s1.c, i1, len)
        : i1 === 0 && s1.c.length === len
          ? s1.c
          : s1.c.slice(i1, i1 + len);
    s2.t = s2.c.length === s2.l ? 0 /* BYTES | UNKNOWN */ : 2; /* PARTIAL */
  } else if (s2.t === 2 /* PARTIAL */ && i2 === s2.c.length) {
    s2.c +=
      s1.t === 4 /* ARRAY */
        ? caml_sub_uint8_array_to_jsbytes(s1.c, i1, len)
        : i1 === 0 && s1.c.length === len
          ? s1.c
          : s1.c.slice(i1, i1 + len);
    s2.t = s2.c.length === s2.l ? 0 /* BYTES | UNKNOWN */ : 2; /* PARTIAL */
  } else {
    if (s2.t !== 4 /* ARRAY */) caml_convert_bytes_to_array(s2);
    var c1 = s1.c,
      c2 = s2.c;
    if (s1.t === 4 /* ARRAY */) {
      if (i2 <= i1) {
        for (var i = 0; i < len; i++) c2[i2 + i] = c1[i1 + i];
      } else {
        for (var i = len - 1; i >= 0; i--) c2[i2 + i] = c1[i1 + i];
      }
    } else {
      var l = Math.min(len, c1.length - i1);
      for (var i = 0; i < l; i++) c2[i2 + i] = c1.charCodeAt(i1 + i);
      for (; i < len; i++) c2[i2 + i] = 0;
    }
  }
  return 0;
}

//Provides: caml_blit_string
//Requires: caml_blit_bytes, caml_bytes_of_string
function caml_blit_string(a, b, c, d, e) {
  caml_blit_bytes(caml_bytes_of_string(a), b, c, d, e);
  return 0;
}

//Provides: caml_ml_bytes_length const
function caml_ml_bytes_length(s) {
  return s.l;
}

//Provides: caml_string_concat const
//If: js-string
function caml_string_concat(a, b) {
  return a + b;
}

//Provides: caml_string_concat const
//Requires: caml_convert_string_to_bytes, MlBytes
//If: !js-string
function caml_string_concat(s1, s2) {
  s1.t & 6 && caml_convert_string_to_bytes(s1);
  s2.t & 6 && caml_convert_string_to_bytes(s2);
  return new MlBytes(0, s1.c + s2.c, s1.l + s2.l);
}

//Provides: caml_string_unsafe_get const
//If: js-string
function caml_string_unsafe_get(s, i) {
  return s.charCodeAt(i);
}

//Provides: caml_ml_string_length const
//If: js-string
function caml_ml_string_length(s) {
  return s.length;
}

//Provides: caml_string_compare const
//If: js-string
function caml_string_compare(s1, s2) {
  return s1 < s2 ? -1 : s1 > s2 ? 1 : 0;
}

//Provides: caml_string_equal const
//If: js-string
function caml_string_equal(s1, s2) {
  if (s1 === s2) return 1;
  return 0;
}

//Provides: caml_string_lessequal const
//If: js-string
function caml_string_lessequal(s1, s2) {
  return s1 <= s2 ? 1 : 0;
}

//Provides: caml_string_lessthan const
//If: js-string
function caml_string_lessthan(s1, s2) {
  return s1 < s2 ? 1 : 0;
}

//Provides: caml_string_of_bytes
//Requires: caml_convert_string_to_bytes, caml_string_of_jsbytes
//If: js-string
function caml_string_of_bytes(s) {
  s.t & 6 && caml_convert_string_to_bytes(s);
  return caml_string_of_jsbytes(s.c);
}

//Provides: caml_bytes_of_string const
//Requires: caml_bytes_of_jsbytes, caml_jsbytes_of_string
//If: js-string
function caml_bytes_of_string(s) {
  return caml_bytes_of_jsbytes(caml_jsbytes_of_string(s));
}

//Provides: caml_string_of_jsbytes const
//If: js-string
function caml_string_of_jsbytes(x) {
  return x;
}

//Provides: caml_jsbytes_of_string const
//If: js-string
function caml_jsbytes_of_string(x) {
  return x;
}

//Provides: jsoo_text_decoder_buff
var jsoo_text_decoder_buff = new ArrayBuffer(1024);

//Provides: caml_jsstring_of_string const
//Requires: jsoo_is_ascii
//Requires: jsoo_text_decoder
//Requires: jsoo_text_decoder_buff
//If: js-string
function caml_jsstring_of_string(s) {
  if (jsoo_is_ascii(s)) return s;
  var a =
    s.length <= jsoo_text_decoder_buff.byteLength
      ? new Uint8Array(jsoo_text_decoder_buff, 0, s.length)
      : new Uint8Array(s.length);
  for (var i = 0; i < s.length; i++) {
    a[i] = s.charCodeAt(i);
  }
  return jsoo_text_decoder.decode(a);
}

//Provides: caml_string_of_jsstring const
//Requires: caml_string_of_array
//Requires: jsoo_text_encoder
//Requires: jsoo_is_ascii, caml_string_of_jsbytes
//If: js-string
function caml_string_of_jsstring(s) {
  if (jsoo_is_ascii(s)) return caml_string_of_jsbytes(s);
  var a = jsoo_text_encoder.encode(s);
  return caml_string_of_array(a);
}

//Provides: caml_bytes_of_jsbytes const
//Requires: MlBytes
function caml_bytes_of_jsbytes(s) {
  return new MlBytes(0, s, s.length);
}

// The compiler emits large binary string constants as base64 literals
// (without padding), since base64 is far more compact than "\xNN" escapes.
// They are decoded by [caml_string_of_base64] (OCaml strings) and
// [caml_jsbytes_of_base64] (JS strings of bytes, code units 0..255).
// [caml_bytes_of_base64] decodes to OCaml bytes.

//Provides: jsoo_base64_decode
// [atob], for engines lacking it (e.g. QuickJS).
function jsoo_base64_decode(s) {
  // Value of a character of the alphabet A-Z a-z 0-9 + /
  function sextet(c) {
    if (c >= 97) return c - 71; // a-z
    if (c >= 65) return c - 65; // A-Z
    if (c >= 48) return c + 4; // 0-9
    return c === 43 ? 62 : 63; // + /
  }
  var len = s.length;
  while (len > 0 && s.charCodeAt(len - 1) === 61 /* '=' */) len--;
  var out = new Array((len * 3) >> 2);
  var acc = 0;
  var bits = 0;
  var j = 0;
  for (var i = 0; i < len; i++) {
    acc = (acc << 6) | sextet(s.charCodeAt(i));
    bits += 6;
    if (bits >= 8) {
      bits -= 8;
      out[j++] = String.fromCharCode((acc >> bits) & 0xff);
    }
  }
  return out.join("");
}

//Provides: caml_jsbytes_of_base64 const
//Requires: jsoo_base64_decode
function caml_jsbytes_of_base64(s) {
  return typeof globalThis.atob === "function"
    ? globalThis.atob(s)
    : jsoo_base64_decode(s);
}

//Provides: caml_bytes_of_base64 const
//Requires: caml_jsbytes_of_base64, caml_bytes_of_jsbytes
//Requires: caml_bytes_of_uint8_array
function caml_bytes_of_base64(s) {
  // Decode straight into the byte-array representation when possible.
  if (typeof Uint8Array.fromBase64 === "function")
    return caml_bytes_of_uint8_array(Uint8Array.fromBase64(s));
  return caml_bytes_of_jsbytes(caml_jsbytes_of_base64(s));
}

//Provides: caml_string_of_base64 const
//Requires: caml_jsbytes_of_base64
//If: js-string
function caml_string_of_base64(s) {
  return caml_jsbytes_of_base64(s);
}

//Provides: caml_string_of_base64 const
//Requires: caml_bytes_of_base64
//If: !js-string
function caml_string_of_base64(s) {
  return caml_bytes_of_base64(s);
}

// The section below should be used when use-js-string=false

//Provides: caml_string_unsafe_get const
//Requires: caml_bytes_unsafe_get
//If: !js-string
function caml_string_unsafe_get(s, i) {
  return caml_bytes_unsafe_get(s, i);
}

//Provides: caml_string_unsafe_set
//Requires: caml_bytes_unsafe_set
//If: !js-string
function caml_string_unsafe_set(s, i, c) {
  return caml_bytes_unsafe_set(s, i, c);
}

//Provides: caml_ml_string_length const
//Requires: caml_ml_bytes_length
//If: !js-string
function caml_ml_string_length(s) {
  return caml_ml_bytes_length(s);
}

//Provides: caml_string_compare
//Requires: caml_bytes_compare
//If: !js-string
function caml_string_compare(s1, s2) {
  return caml_bytes_compare(s1, s2);
}

//Provides: caml_string_equal
//Requires: caml_bytes_equal
//If: !js-string
function caml_string_equal(s1, s2) {
  return caml_bytes_equal(s1, s2);
}

//Provides: caml_string_lessequal
//Requires: caml_bytes_lessequal
//If: !js-string
function caml_string_lessequal(s1, s2) {
  return caml_bytes_lessequal(s1, s2);
}

//Provides: caml_string_lessthan
//Requires: caml_bytes_lessthan
//If: !js-string
function caml_string_lessthan(s1, s2) {
  return caml_bytes_lessthan(s1, s2);
}

//Provides: caml_string_of_bytes
//If: !js-string
function caml_string_of_bytes(s) {
  return s;
}

//Provides: caml_bytes_of_string const
//If: !js-string
function caml_bytes_of_string(s) {
  return s;
}

//Provides: caml_string_of_jsbytes const
//Requires: caml_bytes_of_jsbytes
//If: !js-string
function caml_string_of_jsbytes(s) {
  return caml_bytes_of_jsbytes(s);
}

//Provides: caml_jsbytes_of_string const
//Requires: caml_convert_string_to_bytes
//If: !js-string
function caml_jsbytes_of_string(s) {
  s.t & 6 && caml_convert_string_to_bytes(s);
  return s.c;
}

//Provides: caml_jsstring_of_string mutable (const)
//If: !js-string
function caml_jsstring_of_string(s) {
  return s.toUtf16();
}

//Provides: caml_string_of_jsstring
//Requires: caml_bytes_of_utf16_jsstring
//If: !js-string
function caml_string_of_jsstring(s) {
  return caml_bytes_of_utf16_jsstring(s);
}

//Provides: caml_is_ml_bytes
//Requires: MlBytes
function caml_is_ml_bytes(s) {
  return s instanceof MlBytes;
}

//Provides: caml_ml_bytes_content
//Requires: MlBytes, caml_convert_string_to_bytes
//Returns a (full) string of bytes or an array
function caml_ml_bytes_content(s) {
  switch (s.t & 6) {
    case 2 /* PARTIAL */:
      caml_convert_string_to_bytes(s);
      return s.c;
    default: /* BYTES or ARRAY */
      return s.c;
  }
}

//Provides: caml_is_ml_string
//If: js-string
function caml_is_ml_string(s) {
  // biome-ignore lint/suspicious/noControlCharactersInRegex: expected
  return typeof s === "string" && !/[^\x00-\xff]/.test(s);
}

//Provides: caml_is_ml_string
//Requires: caml_is_ml_bytes
//If: !js-string
function caml_is_ml_string(s) {
  return caml_is_ml_bytes(s);
}

// The functions below are deprecated

//Provides: caml_js_to_byte_string const
//Requires: caml_string_of_jsbytes
//Deprecated: Use [caml_string_of_jsbytes] instead
function caml_js_to_byte_string(s) {
  return caml_string_of_jsbytes(s);
}

//Provides: caml_js_from_string mutable (const)
//Requires: caml_jsstring_of_string
//Deprecated: Use [caml_jsstring_of_string] instead
function caml_js_from_string(s) {
  return caml_jsstring_of_string(s);
}

//Provides: caml_to_js_string mutable (const)
//Requires: caml_jsstring_of_string
//Deprecated: Use [caml_jsstring_of_string] instead
function caml_to_js_string(s) {
  return caml_jsstring_of_string(s);
}

//Provides: caml_js_to_string const
//Requires: caml_string_of_jsstring
//Deprecated: Use [caml_string_of_jsstring] instead
function caml_js_to_string(s) {
  return caml_string_of_jsstring(s);
}

//Provides: caml_array_of_string
//Requires: caml_uint8_array_of_string
//Deprecated: Use [caml_uint8_array_of_string] instead
function caml_array_of_string(x) {
  return caml_uint8_array_of_string(x);
}

//Provides: caml_array_of_bytes
//Requires: caml_uint8_array_of_bytes
//Deprecated: Use [caml_uint8_array_of_bytes] instead
function caml_array_of_bytes(x) {
  return caml_uint8_array_of_bytes(x);
}

//Provides: caml_new_string
//Requires: caml_string_of_jsbytes
//Deprecated: Use [caml_string_of_jsbytes] instead
function caml_new_string(s) {
  return caml_string_of_jsbytes(s);
}
