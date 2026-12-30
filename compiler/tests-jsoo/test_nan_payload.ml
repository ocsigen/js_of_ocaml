(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2020 Hugo Heuzard
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(* The payload and the sign of NaNs, compared with native code.

   In native code and with Wasm, the bits of a NaN are preserved.

   With JavaScript, this depends on the engine. With V8 and QuickJS:
   - signaling NaNs are made quiet by the runtime when converting
     between floats and their bits;
   - the payload and the sign of a quiet NaN are preserved as long as
     the float is not stored in a block. V8 can replace a NaN stored
     in an array by the canonical NaN, depending on the internal
     representation of the array, so the tests which store NaNs in
     blocks are not run with JavaScript;
   - a NaN constant is emitted as [NaN], the canonical NaN, unless the
     compiler computes its bits statically.
   JavaScriptCore (bun) turns every NaN into the canonical NaN as soon
   as it is held as a JavaScript number, so nothing is preserved there. *)

let o = Sys.opaque_identity

let quiet =
  [ 0x7FF8000000000000L
  ; 0xFFF8000000000000L
  ; 0x7FF8000000000001L
  ; 0x7FF800000000BEEFL
  ; 0x7FFFFFFFFFFFFFFFL
  ; 0xFFFFFFFFFFFFFFFFL
  ]

let signaling =
  [ 0x7FF0000000000001L
  ; 0x7FF4000000000000L
  ; 0x7FF7FFFFFFFFFFFFL
  ; 0xFFF0000000000001L
  ; 0xFFF7FFFFFFFFFFFFL
  ]

let quiet32 = [ 0x7FC00000l; 0xFFC00000l; 0x7FC00001l; 0x7FFFFFFFl; 0xFFFFFFFFl ]

let signaling32 = [ 0x7F800001l; 0x7FA00000l; 0xFF800001l ]

let bits = Int64.bits_of_float

let float b = Int64.float_of_bits (o b)

let hex s =
  String.concat
    ""
    (List.map
       (fun c -> Printf.sprintf "%02x" (Char.code c))
       (List.of_seq (String.to_seq s)))

let roundtrip l =
  List.iter (fun b -> Printf.printf "%016Lx -> %016Lx\n" b (bits (float b))) l

let%expect_test ("bits_of_float (float_of_bits x)" [@when not bun]) =
  roundtrip quiet;
  [%expect
    {|
           7ff8000000000000 -> 7ff8000000000000
           fff8000000000000 -> fff8000000000000
           7ff8000000000001 -> 7ff8000000000001
           7ff800000000beef -> 7ff800000000beef
           7fffffffffffffff -> 7fffffffffffffff
           ffffffffffffffff -> ffffffffffffffff
           |}];
  roundtrip signaling;
  [%expect
    ({|
            7ff0000000000001 -> 7ff8000000000001
            7ff4000000000000 -> 7ffc000000000000
            7ff7ffffffffffff -> 7fffffffffffffff
            fff0000000000001 -> fff8000000000001
            fff7ffffffffffff -> ffffffffffffffff
            |}
    [@when js])];
  [%expect
    {|
           7ff0000000000001 -> 7ff0000000000001
           7ff4000000000000 -> 7ff4000000000000
           7ff7ffffffffffff -> 7ff7ffffffffffff
           fff0000000000001 -> fff0000000000001
           fff7ffffffffffff -> fff7ffffffffffff
           |}]

let%expect_test ("constants" [@when not js]) =
  Printf.printf "%016Lx %016Lx\n" (bits nan) (bits (-.nan));
  Printf.printf "%016Lx\n" (bits (Int64.float_of_bits 0x7FF800000000BEEFL));
  Printf.printf "%016Lx\n" (bits (Int64.float_of_bits 0xFFFFFFFFFFFFFFFFL));
  [%expect
    {|
           7ff8000000000001 fff8000000000001
           7ff800000000beef
           ffffffffffffffff
           |}];
  Printf.printf "%016Lx\n" (bits (Int64.float_of_bits 0x7FF0000000000001L));
  Printf.printf "%016Lx\n" (bits (Int64.float_of_bits 0xFFF7FFFFFFFFFFFFL));
  [%expect {|
           7ff0000000000001
           fff7ffffffffffff
           |}]

let roundtrip32 l =
  List.iter
    (fun b ->
      let f = Int32.float_of_bits (o b) in
      Printf.printf "%08lx -> %016Lx -> %08lx\n" b (bits f) (Int32.bits_of_float f))
    l

let%expect_test ("single precision" [@when not bun]) =
  roundtrip32 quiet32;
  [%expect
    {|
           7fc00000 -> 7ff8000000000000 -> 7fc00000
           ffc00000 -> fff8000000000000 -> ffc00000
           7fc00001 -> 7ff8000020000000 -> 7fc00001
           7fffffff -> 7fffffffe0000000 -> 7fffffff
           ffffffff -> ffffffffe0000000 -> ffffffff
           |}];
  roundtrip32 signaling32;
  [%expect
    {|
           7f800001 -> 7ff8000020000000 -> 7fc00001
           7fa00000 -> 7ffc000000000000 -> 7fe00000
           ff800001 -> fff8000020000000 -> ffc00001
           |}]

let sign l =
  List.iter
    (fun b ->
      let f = float b in
      Printf.printf
        "%016Lx: sign_bit %b, neg %016Lx, abs %016Lx, copy_sign %016Lx %g\n"
        b
        (Float.sign_bit f)
        (bits (-.f))
        (bits (Float.abs f))
        (bits (Float.copy_sign f (-1.)))
        (Float.copy_sign 1. f))
    l

let%expect_test ("sign" [@when not bun]) =
  sign quiet;
  [%expect
    ({|
            7ff8000000000000: sign_bit false, neg fff8000000000000, abs 7ff8000000000000, copy_sign fff8000000000000 1
            fff8000000000000: sign_bit false, neg 7ff8000000000000, abs 7ff8000000000000, copy_sign fff8000000000000 1
            7ff8000000000001: sign_bit false, neg fff8000000000001, abs 7ff8000000000001, copy_sign fff8000000000001 1
            7ff800000000beef: sign_bit false, neg fff800000000beef, abs 7ff800000000beef, copy_sign fff800000000beef 1
            7fffffffffffffff: sign_bit false, neg ffffffffffffffff, abs 7fffffffffffffff, copy_sign ffffffffffffffff 1
            ffffffffffffffff: sign_bit false, neg 7fffffffffffffff, abs 7fffffffffffffff, copy_sign ffffffffffffffff 1
            |}
    [@when js])];
  [%expect
    {|
           7ff8000000000000: sign_bit false, neg fff8000000000000, abs 7ff8000000000000, copy_sign fff8000000000000 1
           fff8000000000000: sign_bit true, neg 7ff8000000000000, abs 7ff8000000000000, copy_sign fff8000000000000 -1
           7ff8000000000001: sign_bit false, neg fff8000000000001, abs 7ff8000000000001, copy_sign fff8000000000001 1
           7ff800000000beef: sign_bit false, neg fff800000000beef, abs 7ff800000000beef, copy_sign fff800000000beef 1
           7fffffffffffffff: sign_bit false, neg ffffffffffffffff, abs 7fffffffffffffff, copy_sign ffffffffffffffff 1
           ffffffffffffffff: sign_bit true, neg 7fffffffffffffff, abs 7fffffffffffffff, copy_sign ffffffffffffffff -1
           |}];
  sign signaling;
  [%expect
    ({|
            7ff0000000000001: sign_bit false, neg fff8000000000001, abs 7ff8000000000001, copy_sign fff8000000000001 1
            7ff4000000000000: sign_bit false, neg fffc000000000000, abs 7ffc000000000000, copy_sign fffc000000000000 1
            7ff7ffffffffffff: sign_bit false, neg ffffffffffffffff, abs 7fffffffffffffff, copy_sign ffffffffffffffff 1
            fff0000000000001: sign_bit false, neg 7ff8000000000001, abs 7ff8000000000001, copy_sign fff8000000000001 1
            fff7ffffffffffff: sign_bit false, neg 7fffffffffffffff, abs 7fffffffffffffff, copy_sign ffffffffffffffff 1
            |}
    [@when js])];
  [%expect
    {|
           7ff0000000000001: sign_bit false, neg fff0000000000001, abs 7ff0000000000001, copy_sign fff0000000000001 1
           7ff4000000000000: sign_bit false, neg fff4000000000000, abs 7ff4000000000000, copy_sign fff4000000000000 1
           7ff7ffffffffffff: sign_bit false, neg fff7ffffffffffff, abs 7ff7ffffffffffff, copy_sign fff7ffffffffffff 1
           fff0000000000001: sign_bit true, neg 7ff0000000000001, abs 7ff0000000000001, copy_sign fff0000000000001 -1
           fff7ffffffffffff: sign_bit true, neg 7ff7ffffffffffff, abs 7ff7ffffffffffff, copy_sign fff7ffffffffffff -1
           |}]

let stored l =
  List.iter
    (fun b ->
      let f = float b in
      let by = Bytes.create 8 in
      Bytes.set_int64_le by 0 (bits f);
      let ba = Bigarray.(Array1.create float64 c_layout 1) in
      ba.{0} <- f;
      Printf.printf
        "%016Lx: bytes %s, bigarray %016Lx\n"
        b
        (hex (Bytes.to_string by))
        (bits ba.{0}))
    l

let%expect_test ("stored in memory" [@when not bun]) =
  stored quiet;
  [%expect
    {|
           7ff8000000000000: bytes 000000000000f87f, bigarray 7ff8000000000000
           fff8000000000000: bytes 000000000000f8ff, bigarray fff8000000000000
           7ff8000000000001: bytes 010000000000f87f, bigarray 7ff8000000000001
           7ff800000000beef: bytes efbe00000000f87f, bigarray 7ff800000000beef
           7fffffffffffffff: bytes ffffffffffffff7f, bigarray 7fffffffffffffff
           ffffffffffffffff: bytes ffffffffffffffff, bigarray ffffffffffffffff
           |}];
  stored signaling;
  [%expect
    ({|
            7ff0000000000001: bytes 010000000000f87f, bigarray 7ff8000000000001
            7ff4000000000000: bytes 000000000000fc7f, bigarray 7ffc000000000000
            7ff7ffffffffffff: bytes ffffffffffffff7f, bigarray 7fffffffffffffff
            fff0000000000001: bytes 010000000000f8ff, bigarray fff8000000000001
            fff7ffffffffffff: bytes ffffffffffffffff, bigarray ffffffffffffffff
            |}
    [@when js])];
  [%expect
    {|
           7ff0000000000001: bytes 010000000000f07f, bigarray 7ff0000000000001
           7ff4000000000000: bytes 000000000000f47f, bigarray 7ff4000000000000
           7ff7ffffffffffff: bytes fffffffffffff77f, bigarray 7ff7ffffffffffff
           fff0000000000001: bytes 010000000000f0ff, bigarray fff0000000000001
           fff7ffffffffffff: bytes fffffffffffff7ff, bigarray fff7ffffffffffff
           |}]

let stored_in_blocks l =
  List.iter
    (fun b ->
      let f = float b in
      let a = o [| f; 1. |] in
      let r = o (ref f) in
      let fa = Float.Array.make 2 f in
      let l = o [ f ] in
      Printf.printf
        "%016Lx: array %016Lx, ref %016Lx, floatarray %016Lx, list %016Lx\n"
        b
        (bits a.(0))
        (bits !r)
        (bits (Float.Array.get fa 1))
        (bits (List.hd l)))
    l

let%expect_test ("stored in blocks" [@when not js]) =
  stored_in_blocks (quiet @ signaling);
  [%expect
    {|
           7ff8000000000000: array 7ff8000000000000, ref 7ff8000000000000, floatarray 7ff8000000000000, list 7ff8000000000000
           fff8000000000000: array fff8000000000000, ref fff8000000000000, floatarray fff8000000000000, list fff8000000000000
           7ff8000000000001: array 7ff8000000000001, ref 7ff8000000000001, floatarray 7ff8000000000001, list 7ff8000000000001
           7ff800000000beef: array 7ff800000000beef, ref 7ff800000000beef, floatarray 7ff800000000beef, list 7ff800000000beef
           7fffffffffffffff: array 7fffffffffffffff, ref 7fffffffffffffff, floatarray 7fffffffffffffff, list 7fffffffffffffff
           ffffffffffffffff: array ffffffffffffffff, ref ffffffffffffffff, floatarray ffffffffffffffff, list ffffffffffffffff
           7ff0000000000001: array 7ff0000000000001, ref 7ff0000000000001, floatarray 7ff0000000000001, list 7ff0000000000001
           7ff4000000000000: array 7ff4000000000000, ref 7ff4000000000000, floatarray 7ff4000000000000, list 7ff4000000000000
           7ff7ffffffffffff: array 7ff7ffffffffffff, ref 7ff7ffffffffffff, floatarray 7ff7ffffffffffff, list 7ff7ffffffffffff
           fff0000000000001: array fff0000000000001, ref fff0000000000001, floatarray fff0000000000001, list fff0000000000001
           fff7ffffffffffff: array fff7ffffffffffff, ref fff7ffffffffffff, floatarray fff7ffffffffffff, list fff7ffffffffffff
           |}]

(* Skip the header of the marshalled data *)
let data s = hex (String.sub s 20 (String.length s - 20))

let marshal l =
  List.iter
    (fun b ->
      let f = float b in
      let s = Marshal.to_string f [] in
      let f' : float = Marshal.from_string s 0 in
      Printf.printf "%016Lx -> %s -> %016Lx\n" b (data s) (bits f'))
    l

let%expect_test ("marshal" [@when not bun]) =
  marshal quiet;
  [%expect
    {|
           7ff8000000000000 -> 0c000000000000f87f -> 7ff8000000000000
           fff8000000000000 -> 0c000000000000f8ff -> fff8000000000000
           7ff8000000000001 -> 0c010000000000f87f -> 7ff8000000000001
           7ff800000000beef -> 0cefbe00000000f87f -> 7ff800000000beef
           7fffffffffffffff -> 0cffffffffffffff7f -> 7fffffffffffffff
           ffffffffffffffff -> 0cffffffffffffffff -> ffffffffffffffff
           |}];
  marshal signaling;
  [%expect
    ({|
            7ff0000000000001 -> 0c010000000000f87f -> 7ff8000000000001
            7ff4000000000000 -> 0c000000000000fc7f -> 7ffc000000000000
            7ff7ffffffffffff -> 0cffffffffffffff7f -> 7fffffffffffffff
            fff0000000000001 -> 0c010000000000f8ff -> fff8000000000001
            fff7ffffffffffff -> 0cffffffffffffffff -> ffffffffffffffff
            |}
    [@when js])];
  [%expect
    {|
           7ff0000000000001 -> 0c010000000000f07f -> 7ff0000000000001
           7ff4000000000000 -> 0c000000000000f47f -> 7ff4000000000000
           7ff7ffffffffffff -> 0cfffffffffffff77f -> 7ff7ffffffffffff
           fff0000000000001 -> 0c010000000000f0ff -> fff0000000000001
           fff7ffffffffffff -> 0cfffffffffffff7ff -> fff7ffffffffffff
           |}]

let marshal_array l =
  List.iter
    (fun b ->
      let s = Marshal.to_string [| float b; 1. |] [] in
      let a : float array = Marshal.from_string s 0 in
      Printf.printf "%016Lx -> %s -> %016Lx\n" b (data s) (bits a.(0)))
    l

let%expect_test ("marshal a float array" [@when not js]) =
  marshal_array (quiet @ signaling);
  [%expect
    {|
           7ff8000000000000 -> 0e02000000000000f87f000000000000f03f -> 7ff8000000000000
           fff8000000000000 -> 0e02000000000000f8ff000000000000f03f -> fff8000000000000
           7ff8000000000001 -> 0e02010000000000f87f000000000000f03f -> 7ff8000000000001
           7ff800000000beef -> 0e02efbe00000000f87f000000000000f03f -> 7ff800000000beef
           7fffffffffffffff -> 0e02ffffffffffffff7f000000000000f03f -> 7fffffffffffffff
           ffffffffffffffff -> 0e02ffffffffffffffff000000000000f03f -> ffffffffffffffff
           7ff0000000000001 -> 0e02010000000000f07f000000000000f03f -> 7ff0000000000001
           7ff4000000000000 -> 0e02000000000000f47f000000000000f03f -> 7ff4000000000000
           7ff7ffffffffffff -> 0e02fffffffffffff77f000000000000f03f -> 7ff7ffffffffffff
           fff0000000000001 -> 0e02010000000000f0ff000000000000f03f -> fff0000000000001
           fff7ffffffffffff -> 0e02fffffffffffff7ff000000000000f03f -> fff7ffffffffffff
           |}]

(* Read a float as marshalled by native code *)
let unmarshal l =
  List.iter
    (fun b ->
      let by = Bytes.create 8 in
      Bytes.set_int64_le by 0 b;
      let s =
        "\x84\x95\xa6\xbe\x00\x00\x00\x09\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x02\x0c"
        ^ Bytes.to_string by
      in
      let f : float = Marshal.from_string (o s) 0 in
      Printf.printf "%016Lx -> %016Lx\n" b (bits f))
    l

let%expect_test ("unmarshal" [@when not bun]) =
  unmarshal quiet;
  [%expect
    {|
           7ff8000000000000 -> 7ff8000000000000
           fff8000000000000 -> fff8000000000000
           7ff8000000000001 -> 7ff8000000000001
           7ff800000000beef -> 7ff800000000beef
           7fffffffffffffff -> 7fffffffffffffff
           ffffffffffffffff -> ffffffffffffffff
           |}];
  unmarshal signaling;
  [%expect
    ({|
            7ff0000000000001 -> 7ff8000000000001
            7ff4000000000000 -> 7ffc000000000000
            7ff7ffffffffffff -> 7fffffffffffffff
            fff0000000000001 -> fff8000000000001
            fff7ffffffffffff -> ffffffffffffffff
            |}
    [@when js])];
  [%expect
    {|
           7ff0000000000001 -> 7ff0000000000001
           7ff4000000000000 -> 7ff4000000000000
           7ff7ffffffffffff -> 7ff7ffffffffffff
           fff0000000000001 -> fff0000000000001
           fff7ffffffffffff -> fff7ffffffffffff
           |}]

let%expect_test "comparison and hashing" =
  List.iter
    (fun b ->
      let f = float b in
      Printf.printf
        "%016Lx: is_nan %b, compare %d, equal %b, same hash %b\n"
        b
        (Float.is_nan f)
        (compare f nan)
        (f = f)
        (Hashtbl.hash f = Hashtbl.hash nan))
    (quiet @ signaling);
  [%expect
    {|
           7ff8000000000000: is_nan true, compare 0, equal false, same hash true
           fff8000000000000: is_nan true, compare 0, equal false, same hash true
           7ff8000000000001: is_nan true, compare 0, equal false, same hash true
           7ff800000000beef: is_nan true, compare 0, equal false, same hash true
           7fffffffffffffff: is_nan true, compare 0, equal false, same hash true
           ffffffffffffffff: is_nan true, compare 0, equal false, same hash true
           7ff0000000000001: is_nan true, compare 0, equal false, same hash true
           7ff4000000000000: is_nan true, compare 0, equal false, same hash true
           7ff7ffffffffffff: is_nan true, compare 0, equal false, same hash true
           fff0000000000001: is_nan true, compare 0, equal false, same hash true
           fff7ffffffffffff: is_nan true, compare 0, equal false, same hash true
           |}]
