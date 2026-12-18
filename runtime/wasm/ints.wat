;; Wasm_of_ocaml runtime support
;; http://www.ocsigen.org/js_of_ocaml/
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Lesser General Public License as published by
;; the Free Software Foundation, with linking exception;
;; either version 2.1 of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Lesser General Public License for more details.
;;
;; You should have received a copy of the GNU Lesser General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.

(module
   (import "fail" "caml_failwith" (func $caml_failwith (param (ref eq))))
   (import "fail" "caml_invalid_argument"
      (func $caml_invalid_argument (param (ref eq))))
   (import "fail" "caml_raise_zero_divide" (func $caml_raise_zero_divide))

   (type $bytes (array (mut i8)))

   (func (export "caml_format_int")
      (param $v (ref eq)) (param $n (ref eq)) (result (ref eq))
      (return_call $format_int
         (local.get $v)
         (i31.get_s (ref.cast (ref i31) (local.get $n))) (i32.const 1)))

   (func $parse_sign_and_base (export "parse_sign_and_base")
      (param $s (ref $bytes)) (result i32 i32 i32 i32)
      (local $i i32) (local $len i32) (local $c i32)
      (local $signedness i32) (local $sign i32) (local $base i32)
      (local.set $i (i32.const 0))
      (local.set $len (array.len (local.get $s)))
      (local.set $signedness (i32.const 1))
      (local.set $sign (i32.const 1))
      (local.set $base (i32.const 10))
      (if (i32.ne (local.get $len) (i32.const 0))
         (then
            (local.set $c (array.get_u $bytes (local.get $s) (i32.const 0)))
            (if (i32.eq (local.get $c) (@char "-"))
               (then
                  (local.set $sign (i32.const -1))
                  (local.set $i (i32.const 1)))
               (else (if (i32.eq (local.get $c) (@char "+"))
                  (then (local.set $i (i32.const 1))))))))
      (if (i32.lt_s (i32.add (local.get $i) (i32.const 1)) (local.get $len))
         (then (if (i32.eq (array.get_u $bytes (local.get $s) (local.get $i))
                           (i32.const 48))
            (then
               (local.set $c
                  (array.get_u $bytes (local.get $s)
                     (i32.add (local.get $i) (i32.const 1))))
               (if (i32.or (i32.eq (local.get $c) (@char "X"))
                           (i32.eq (local.get $c) (@char "x")))
                  (then
                     (local.set $base (i32.const 16))
                     (local.set $signedness (i32.const 0))
                     (local.set $i (i32.add (local.get $i) (i32.const 2))))
               (else (if (i32.or (i32.eq (local.get $c) (@char "O"))
                                 (i32.eq (local.get $c) (@char "o")))
                  (then
                     (local.set $base (i32.const 8))
                     (local.set $signedness (i32.const 0))
                     (local.set $i (i32.add (local.get $i) (i32.const 2))))
               (else (if (i32.or (i32.eq (local.get $c) (@char "B"))
                                 (i32.eq (local.get $c) (@char "b")))
                  (then
                     (local.set $base (i32.const 2))
                     (local.set $signedness (i32.const 0))
                     (local.set $i (i32.add (local.get $i) (i32.const 2))))
               (else (if (i32.or (i32.eq (local.get $c) (@char "U"))
                                 (i32.eq (local.get $c) (@char "u")))
                  (then
                     (local.set $signedness (i32.const 0))
                     (local.set $i (i32.add (local.get $i)
                        (i32.const 2)))))))))))))))
      (local.get $i) (local.get $signedness) (local.get $sign)
      (local.get $base))

   (func $parse_digit (export "parse_digit") (param $c i32) (result i32)
      (if (i32.lt_u (i32.sub (local.get $c) (@char "0")) (i32.const 10))
         (then (return (i32.sub (local.get $c) (@char "0")))))
      (if (i32.lt_u (i32.sub (local.get $c) (@char "A")) (i32.const 26))
         (then (return (i32.sub (local.get $c) (i32.const 55)))))
      (if (i32.lt_u (i32.sub (local.get $c) (@char "a")) (i32.const 26))
         (then (return (i32.sub (local.get $c) (i32.const 87)))))
      (return (i32.const -1)))

   (func $parse_int (export "parse_int")
      (param $v (ref eq)) (param $nbits i32) (param $errmsg (ref eq))
      (result i32)
      (local $s (ref $bytes))
      (local $i i32) (local $len i32) (local $d i32) (local $c i32)
      (local $signedness i32) (local $sign i32) (local $base i32)
      (local $res i32) (local $threshold i32)
      (local.set $s (ref.cast (ref $bytes) (local.get $v)))
      (local.set $len (array.len (local.get $s)))
      (if (i32.eqz (local.get $len))
        (then (call $caml_failwith (local.get $errmsg))))
      (call $parse_sign_and_base (local.get $s))
      (local.set $base)
      (local.set $sign)
      (local.set $signedness)
      (local.set $i)
      (local.set $threshold (i32.div_u (i32.const -1) (local.get $base)))
      (if (i32.ge_s (local.get $i) (local.get $len))
         (then (call $caml_failwith (local.get $errmsg)) (unreachable)))
      (local.set $d
         (call $parse_digit (array.get_u $bytes (local.get $s) (local.get $i))))
      (if (i32.ge_u (local.get $d) (local.get $base))
         (then (call $caml_failwith (local.get $errmsg))))
      (local.set $res (local.get $d))
      (loop $loop
         (local.set $i (i32.add (local.get $i) (i32.const 1)))
         (if (i32.lt_s (local.get $i) (local.get $len))
            (then
               (local.set $c (array.get_u $bytes (local.get $s) (local.get $i)))
               (br_if $loop (i32.eq (local.get $c) (@char "_")))
               (local.set $d (call $parse_digit (local.get $c)))
               (if (i32.ge_u (local.get $d) (local.get $base))
                  (then (call $caml_failwith (local.get $errmsg))))
               (if (i32.gt_u (local.get $res) (local.get $threshold))
                  (then (call $caml_failwith (local.get $errmsg))))
               (local.set $res
                  (i32.add (i32.mul (local.get $res) (local.get $base))
                           (local.get $d)))
               (if (i32.lt_u (local.get $res) (local.get $d))
                  (then (call $caml_failwith (local.get $errmsg))))
               (br $loop))))
      (if (local.get $signedness)
         (then
            (local.set $threshold
               (i32.shl (i32.const 1)
                  (i32.sub (local.get $nbits) (i32.const 1))))
            (if (i32.gt_s (local.get $sign) (i32.const 0))
               (then
                  (if (i32.ge_u (local.get $res) (local.get $threshold))
                     (then (call $caml_failwith (local.get $errmsg)))))
               (else
                  (if (i32.gt_u (local.get $res) (local.get $threshold))
                     (then (call $caml_failwith (local.get $errmsg)))))))
         (else
            (if (i32.and
                   (i32.lt_u (local.get $nbits) (i32.const 32))
                   (i32.ge_u (local.get $res)
                     (i32.shl (i32.const 1) (local.get $nbits))))
               (then (call $caml_failwith (local.get $errmsg))))))
      (if (i32.lt_s (local.get $sign) (i32.const 0))
         (then (local.set $res (i32.sub (i32.const 0) (local.get $res)))))
      (local.get $res))

   (@string $INT_ERRMSG "int_of_string")

   (func (export "caml_int_of_string")
      (param $v (ref eq)) (result (ref eq))
      (ref.i31
         (call $parse_int
            (local.get $v) (i32.const 31) (global.get $INT_ERRMSG))))

   (@string $INT8_ERRMSG "Int8.of_string")

   (func (export "caml_int8_of_string")
      (param $v (ref eq)) (result (ref eq))
      (ref.i31
         (i32.extend8_s
            (call $parse_int
               (local.get $v) (i32.const 8) (global.get $INT8_ERRMSG)))))

   (@string $INT16_ERRMSG "Int16.of_string")

   (func (export "caml_int16_of_string")
      (param $v (ref eq)) (result (ref eq))
      (ref.i31
         (i32.extend16_s
            (call $parse_int
               (local.get $v) (i32.const 16) (global.get $INT16_ERRMSG)))))

   (func (export "caml_bswap16") (param $vx (ref eq)) (result (ref eq))
      (local $x i32)
      (local.set $x (i31.get_s (ref.cast (ref i31) (local.get $vx))))
      (ref.i31
         (i32.or
            (i32.shl (i32.and (local.get $x) (i32.const 0xFF)) (i32.const 8))
            (i32.and
               (i32.shr_u (local.get $x) (i32.const 8)) (i32.const 0xFF)))))

   (func (export "caml_int_unsigned_div")
      (param $vx (ref eq)) (param $vy (ref eq)) (result (ref eq))
      (local $x i32) (local $y i32)
      (local.set $x (i31.get_u (ref.cast (ref i31) (local.get $vx))))
      (local.set $y (i31.get_u (ref.cast (ref i31) (local.get $vy))))
      (if (i32.eqz (local.get $y)) (then (call $caml_raise_zero_divide)))
      (ref.i31 (i32.div_u (local.get $x) (local.get $y))))

   (func (export "caml_int_unsigned_mod")
      (param $vx (ref eq)) (param $vy (ref eq)) (result (ref eq))
      (local $x i32) (local $y i32)
      (local.set $x (i31.get_u (ref.cast (ref i31) (local.get $vx))))
      (local.set $y (i31.get_u (ref.cast (ref i31) (local.get $vy))))
      (if (i32.eqz (local.get $y)) (then (call $caml_raise_zero_divide)))
      (ref.i31 (i32.rem_u (local.get $x) (local.get $y))))

   (type $chars (array i8))

   (global $lowercase_hex_table (export "lowercase_hex_table") (ref $chars)
      (array.new_fixed $chars 16
         (@char "0") (@char "1") (@char "2") (@char "3")
         (@char "4") (@char "5") (@char "6") (@char "7")
         (@char "8") (@char "9") (@char "a") (@char "b")
         (@char "c") (@char "d") (@char "e") (@char "f")))

   (global $uppercase_hex_table (export "uppercase_hex_table") (ref $chars)
      (array.new_fixed $chars 16
         (@char "0") (@char "1") (@char "2") (@char "3")
         (@char "4") (@char "5") (@char "6") (@char "7")
         (@char "8") (@char "9") (@char "A") (@char "B")
         (@char "C") (@char "D") (@char "E") (@char "F")))

   (type $int64s (array i64))

   (global $pow10 (export "pow10") (ref $int64s)
      (array.new_fixed $int64s 20
         (i64.const 1) (i64.const 10) (i64.const 100) (i64.const 1000)
         (i64.const 10000) (i64.const 100000) (i64.const 1000000)
         (i64.const 10000000) (i64.const 100000000) (i64.const 1000000000)
         (i64.const 10000000000) (i64.const 100000000000)
         (i64.const 1000000000000) (i64.const 10000000000000)
         (i64.const 100000000000000) (i64.const 1000000000000000)
         (i64.const 10000000000000000) (i64.const 100000000000000000)
         (i64.const 1000000000000000000)
         (i64.const 10000000000000000000)))

   ;; Number of decimal digits of n (unsigned; 1 for 0). With b the number
   ;; of bits of m = n | 1, t = floor(b * 1233 / 4096), an approximation
   ;; of b * log10(2), is either the number of digits of m or one less.
   ;; m has as many digits as n, as n + 1 is a power of 10 only for n odd.
   (func $num_digits (export "num_digits") (param $n i64) (result i32)
      (local $t i32)
      (local.set $n (i64.or (local.get $n) (i64.const 1)))
      (local.set $t
         (i32.shr_u
            (i32.mul
               (i32.sub (i32.const 64)
                  (i32.wrap_i64 (i64.clz (local.get $n))))
               (i32.const 1233))
            (i32.const 12)))
      (i32.add (local.get $t)
         (i64.ge_u (local.get $n)
            (array.get $int64s (global.get $pow10) (local.get $t)))))

   ;; Write the two digits of j < 100 at positions i and i + 1 of s
   ;; (V8 inlines it; Binaryen does not, as it has two call sites)
   (func $write_two_digits (param $s (ref $bytes)) (param $i i32) (param $j i32)
      (local $t i32)
      ;; j / 10 = (j * 103) >> 10 for j < 100
      (local.set $t
         (i32.shr_u (i32.mul (local.get $j) (i32.const 103)) (i32.const 10)))
      (array.set $bytes (local.get $s) (local.get $i)
         (i32.add (@char "0") (local.get $t)))
      (array.set $bytes (local.get $s) (i32.add (local.get $i) (i32.const 1))
         (i32.add (@char "0")
            (i32.sub (local.get $j) (i32.mul (local.get $t) (i32.const 10))))))

   ;; Write the num_digits(n) decimal digits of n (unsigned) in s, ending
   ;; just before position i. Two digits per iteration, to halve the
   ;; chain of divisions.
   (func $write_decimal (export "write_decimal")
      (param $s (ref $bytes)) (param $i i32) (param $n i64)
      (local $q i64)
      (loop $loop
         (if (i64.ge_u (local.get $n) (i64.const 100))
            (then
               (local.set $q (i64.div_u (local.get $n) (i64.const 100)))
               (local.set $i (i32.sub (local.get $i) (i32.const 2)))
               (call $write_two_digits (local.get $s) (local.get $i)
                  (i32.wrap_i64
                     (i64.sub (local.get $n)
                        (i64.mul (local.get $q) (i64.const 100)))))
               (local.set $n (local.get $q))
               (br $loop))))
      (if (i64.ge_u (local.get $n) (i64.const 10))
         (then
            (call $write_two_digits (local.get $s)
               (i32.sub (local.get $i) (i32.const 2))
               (i32.wrap_i64 (local.get $n))))
         (else
            (array.set $bytes (local.get $s)
               (i32.sub (local.get $i) (i32.const 1))
               (i32.add (@char "0") (i32.wrap_i64 (local.get $n)))))))

   ;; The sign character of a number: "-" if negative, or else "+" or " "
   ;; for sign styles 1 and 2, or 0 for none
   (func $decimal_sign (export "decimal_sign")
      (param $negative i32) (param $sign_style i32) (result i32)
      (if (result i32) (local.get $negative)
         (then (@char "-"))
         (else
            (if (result i32) (local.get $sign_style)
               (then
                  (select (@char "+") (@char " ")
                     (i32.eq (local.get $sign_style) (i32.const 1))))
               (else (i32.const 0))))))

   ;; Format n (unsigned) in decimal, preceded by the character sign
   ;; unless it is 0
   (func $format_decimal (export "format_decimal")
      (param $n i64) (param $sign i32) (result (ref $bytes))
      (local $s (ref $bytes)) (local $len i32)
      (local.set $len
         (i32.add (call $num_digits (local.get $n))
            (i32.ne (local.get $sign) (i32.const 0))))
      ;; filled with the sign; the digits overwrite all but the first byte
      (local.set $s (array.new $bytes (local.get $sign) (local.get $len)))
      (call $write_decimal (local.get $s) (local.get $len) (local.get $n))
      (local.get $s))

   (func $format_int_default (param $d i32) (result (ref eq))
      (local $negative i32)
      (local.set $negative (i32.lt_s (local.get $d) (i32.const 0)))
      (if (local.get $negative)
         (then (local.set $d (i32.sub (i32.const 0) (local.get $d)))))
      (return_call $format_decimal (i64.extend_i32_u (local.get $d))
         (select (@char "-") (i32.const 0) (local.get $negative))))

   (@string $format_error "format_int: bad format")

   (func $parse_int_format (export "parse_int_format")
      (param $s (ref $bytes)) (result i32 i32 i32 i32 i32)
      (local $i i32) (local $len i32) (local $c i32)
      (local $sign_style i32) (local $alternate i32) (local $base i32)
      (local $signed i32) (local $uppercase i32)
      (local.set $len (array.len (local.get $s)))
      (local.set $i (i32.const 1))
      (block $return
         (block $bad_format
            (br_if $bad_format (i32.lt_u (local.get $len) (i32.const 2)))
            (br_if $bad_format
               (i32.ne (array.get_u $bytes (local.get $s) (i32.const 0))
                       (@char "%")))
            ;; flags, in any order ("+" takes precedence over " ")
            (loop $flags
               (br_if $bad_format (i32.eq (local.get $i) (local.get $len)))
               (local.set $c (array.get_u $bytes (local.get $s) (local.get $i)))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (if (i32.eq (local.get $c) (@char "+"))
                  (then
                     (local.set $sign_style (i32.const 1))
                     (br $flags)))
               (if (i32.eq (local.get $c) (@char " "))
                  (then
                     (if (i32.eqz (local.get $sign_style))
                        (then (local.set $sign_style (i32.const 2))))
                     (br $flags)))
               (if (i32.eq (local.get $c) (@char "#"))
                  (then
                     (local.set $alternate (i32.const 1))
                     (br $flags))))
            (local.set $i (i32.sub (local.get $i) (i32.const 1)))
            (if (i32.or (i32.or (i32.eq (local.get $c) (@char "L"))
                                (i32.eq (local.get $c) (@char "l")))
                        (i32.eq (local.get $c) (@char "n")))
               (then
                  (local.set $i (i32.add (local.get $i) (i32.const 1)))
                  (br_if $bad_format (i32.eq (local.get $i) (local.get $len)))
                  (local.set $c
                     (array.get_u $bytes (local.get $s) (local.get $i)))))
            (br_if $bad_format
              (i32.ne (i32.add (local.get $i) (i32.const 1)) (local.get $len)))
            (if (i32.or (i32.eq (local.get $c) (@char "d"))
                        (i32.eq (local.get $c) (@char "i")))
               (then
                  (local.set $base (i32.const 10))
                  (local.set $signed (i32.const 1)))
            (else (if (i32.eq (local.get $c) (@char "u"))
               (then
                  (local.set $base (i32.const 10)))
            (else (if (i32.eq (local.get $c) (@char "x"))
               (then
                  (local.set $base (i32.const 16)))
            (else (if (i32.eq (local.get $c) (@char "X"))
               (then
                  (local.set $base (i32.const 16))
                  (local.set $uppercase (i32.const 1)))
            (else (if (i32.eq (local.get $c) (@char "o"))
               (then
                  (local.set $base (i32.const 8)))
            (else
               (br $bad_format)))))))))))
            (br $return))
         (call $caml_invalid_argument (global.get $format_error)))
      (local.get $sign_style)
      (local.get $alternate)
      (local.get $signed)
      (local.get $base)
      (local.get $uppercase))

   (func $format_int (export "format_int")
      (param $vs (ref eq)) (param $d i32) (param $small i32) (result (ref eq))
      (local $s (ref $bytes))
      (local $sign_style i32) (local $alternate i32) (local $signed i32)
      (local $base i32) (local $uppercase i32)
      (local $negative i32)
      (local $i i32)
      (local $n i32)
      (local $shift i32)
      (local $chars (ref $chars))
      (local.set $s (ref.cast (ref $bytes) (local.get $vs)))
      (if (i32.eq (array.len (local.get $s)) (i32.const 2))
         (then
            (if (i32.eq (array.get_u $bytes (local.get $s) (i32.const 1))
                        (@char "d"))
               (then (return_call $format_int_default (local.get $d))))))
      (call $parse_int_format (local.get $s))
      (local.set $uppercase)
      (local.set $base)
      (local.set $signed)
      (local.set $alternate)
      (local.set $sign_style)
      (if (i32.lt_s (local.get $d) (i32.const 0))
         (then
            (if (local.get $signed)
               (then
                  (local.set $negative (i32.const 1))
                  (local.set $d (i32.sub (i32.const 0) (local.get $d))))
               (else
                  (if (local.get $small)
                     (then
                        (local.set $d
                           (i32.and (local.get $d) (i32.const 0x7fffffff)))))))))
      ;; as in C, the "#" flag is ignored in base 10, and the "+" and " "
      ;; flags for unsigned conversions
      (if (i32.eq (local.get $base) (i32.const 10))
         (then
            (return_call $format_decimal (i64.extend_i32_u (local.get $d))
               (call $decimal_sign (local.get $negative)
                  (select (local.get $sign_style) (i32.const 0)
                     (local.get $signed))))))
      ;; base 8 or 16, unsigned: shift rather than divide by a variable,
      ;; which would be a hardware division
      (local.set $shift
         (select (i32.const 3) (i32.const 4)
            (i32.eq (local.get $base) (i32.const 8))))
      (local.set $n (local.get $d))
      (loop $count
         (local.set $i (i32.add (local.get $i) (i32.const 1)))
         (local.set $n (i32.shr_u (local.get $n) (local.get $shift)))
         (br_if $count (local.get $n)))
      (if (local.get $alternate)
         (then
            (if (local.get $d)
               (then
                  (if (i32.eq (local.get $base) (i32.const 16))
                     (then
                        (local.set $i (i32.add (local.get $i) (i32.const 2)))))
                  (if (i32.eq (local.get $base) (i32.const 8))
                     (then
                        (local.set $i
                           (i32.add (local.get $i) (i32.const 1)))))))))
      (local.set $chars
         (select (result (ref $chars))
            (global.get $uppercase_hex_table)
            (global.get $lowercase_hex_table)
            (local.get $uppercase)))
      (local.set $s (array.new $bytes (i32.const 0) (local.get $i)))
      (loop $write
         (local.set $i (i32.sub (local.get $i) (i32.const 1)))
         (array.set $bytes (local.get $s) (local.get $i)
            (array.get_u $chars (local.get $chars)
               (i32.and (local.get $d)
                  (i32.sub (local.get $base) (i32.const 1)))))
         (local.set $d (i32.shr_u (local.get $d) (local.get $shift)))
         (br_if $write (local.get $d)))
      ;; the "#" prefix, if room was made for it above
      (if (local.get $i)
         (then
            (array.set $bytes (local.get $s) (i32.const 0) (@char "0"))
            (if (i32.eq (local.get $base) (i32.const 16))
               (then
                  (array.set $bytes (local.get $s) (i32.const 1)
                     (select (@char "X") (@char "x")
                        (local.get $uppercase)))))))
      (local.get $s))
)
