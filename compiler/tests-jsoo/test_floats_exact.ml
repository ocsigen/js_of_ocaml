(* Formatting with precisions above 100 (toFixed/toExponential's limit) and
   %f of values >= 1e21 must print the exact decimal expansion, like glibc.
   Native is the oracle, but mingw's printf rounds past ~17 significant
   digits, so this test is disabled on Windows; the js and wasm runtimes are
   OS-independent and still exercised everywhere else. *)

[@@@if ocaml_version >= (4, 14, 0) && os_type <> "Win32"]

let%expect_test "format with large precision" =
  let p (fmt : _ format) x =
    match Printf.sprintf fmt x with
    | s -> print_endline s
    | exception Failure _ -> print_endline "failure"
  in
  p "%.150e" 0.1;
  p "%.110f" 0.1;
  p "%.0f" 1.2345678e22;
  p "%.2f" 1.2345678e22;
  p "%.150e" 2.;
  p "%.110e" 0.;
  p "%.105g" 0.1;
  (* 1e153 has 18 leading nines, the most of any double *)
  p "%.120e" 1e153;
  p "%.110g" 1e153;
  [%expect
    {|
    1.000000000000000055511151231257827021181583404541015625000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000e-01
    0.10000000000000000555111512312578270211815834045410156250000000000000000000000000000000000000000000000000000000
    12345678000000000327680
    12345678000000000327680.00
    2.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000e+00
    0.00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000e+00
    0.1000000000000000055511151231257827021181583404541015625
    9.999999999999999997334030041231537448555390191184366862858401880243696795224237616729197595645671584436693788240287100204e+152
    9.9999999999999999973340300412315374485553901911843668628584018802436967952242376167291975956456715844366937882e+152
    |}]

let p (fmt : _ format) x = print_endline (Printf.sprintf fmt x)

let%expect_test "%g of values >= 1e21" =
  p "%.25g" 1e21;
  p "%.30g" 1.2345678e22;
  [%expect {|
    1000000000000000000000
    12345678000000000327680
    |}]

(* toFixed and toExponential round exact ties away from zero; C rounds them
   to even. *)
let%expect_test "exact ties" =
  p "%.17g" 90.0351715087890625;
  p "%.2f" 0.125;
  p "%.0f" 2.5;
  p "%.0f" 3.5;
  p "%.0e" 25.;
  p "%.2e" 0.5625;
  p "%.3g" 0.5625;
  p "%.10g" 0.65673828125;
  [%expect
    {|
    90.035171508789062
    0.12
    2
    4
    2e+01
    5.62e-01
    0.562
    0.6567382812
    |}]

(* mod_float is computed exactly with integer arithmetic in the Wasm runtime *)
let%expect_test "mod_float" =
  let l =
    [ 0.
    ; -0.
    ; 7.3
    ; -7.3
    ; 3.
    ; 1e300
    ; -1e300
    ; 5e-324
    ; 1e-310
    ; 2.2250738585072014e-308
    ; 1.7976931348623157e308
    ; infinity
    ; nan
    ; 9007199254740993.
    ; 2. *. Float.pi
    ]
  in
  List.iter
    (fun x ->
      List.iter
        (fun y ->
          let r = mod_float x y in
          if Float.is_nan r then print_string " nan" else Printf.printf " %h" r)
        l;
      print_newline ())
    l;
  [%expect
    {|
           nan nan 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0p+0 nan 0x0p+0 0x0p+0
           nan nan -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 nan -0x0p+0 -0x0p+0
           nan nan 0x0p+0 0x0p+0 0x1.4ccccccccccccp+0 0x1.d333333333333p+2 0x1.d333333333333p+2 0x0p+0 0x0.00bf69b0c154dp-1022 0x0p+0 0x1.d333333333333p+2 0x1.d333333333333p+2 nan 0x1.d333333333333p+2 0x1.044df7bbc186cp+0
           nan nan -0x0p+0 -0x0p+0 -0x1.4ccccccccccccp+0 -0x1.d333333333333p+2 -0x1.d333333333333p+2 -0x0p+0 -0x0.00bf69b0c154dp-1022 -0x0p+0 -0x1.d333333333333p+2 -0x1.d333333333333p+2 nan -0x1.d333333333333p+2 -0x1.044df7bbc186cp+0
           nan nan 0x1.8p+1 0x1.8p+1 0x0p+0 0x1.8p+1 0x1.8p+1 0x0p+0 0x0.000f6224cee95p-1022 0x0p+0 0x1.8p+1 0x1.8p+1 nan 0x1.8p+1 0x1.8p+1
           nan nan 0x1.75be2ae1f97ep-1 0x1.75be2ae1f97ep-1 0x0p+0 0x0p+0 0x0p+0 0x0p+0 0x0.00d8205f9c56ep-1022 0x0p+0 0x1.7e43c8800759cp+996 0x1.7e43c8800759cp+996 nan 0x0p+0 0x1.63d315c34e8cp+2
           nan nan -0x1.75be2ae1f97ep-1 -0x1.75be2ae1f97ep-1 -0x0p+0 -0x0p+0 -0x0p+0 -0x0p+0 -0x0.00d8205f9c56ep-1022 -0x0p+0 -0x1.7e43c8800759cp+996 -0x1.7e43c8800759cp+996 nan -0x0p+0 -0x1.63d315c34e8cp+2
           nan nan 0x0.0000000000001p-1022 0x0.0000000000001p-1022 0x0.0000000000001p-1022 0x0.0000000000001p-1022 0x0.0000000000001p-1022 0x0p+0 0x0.0000000000001p-1022 0x0.0000000000001p-1022 0x0.0000000000001p-1022 0x0.0000000000001p-1022 nan 0x0.0000000000001p-1022 0x0.0000000000001p-1022
           nan nan 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022 0x0p+0 0x0p+0 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022 nan 0x0.012688b70e62bp-1022 0x0.012688b70e62bp-1022
           nan nan 0x1p-1022 0x1p-1022 0x1p-1022 0x1p-1022 0x1p-1022 0x0p+0 0x0.00957141866b6p-1022 0x0p+0 0x1p-1022 0x1p-1022 nan 0x1p-1022 0x1p-1022
           nan nan 0x1.4e11ff752adep-2 0x1.4e11ff752adep-2 0x1p+1 0x1.73bd07c60fbc8p+995 0x1.73bd07c60fbc8p+995 0x0p+0 0x0.0080c4d9507a1p-1022 0x0p+0 0x0p+0 0x1.fffffffffffffp+1023 nan 0x0p+0 0x1.294b5eb559b4p-1
           nan nan nan nan nan nan nan nan nan nan nan nan nan nan nan
           nan nan nan nan nan nan nan nan nan nan nan nan nan nan nan
           nan nan 0x1.70381c0e07038p-1 0x1.70381c0e07038p-1 0x1p+1 0x1p+53 0x1p+53 0x0p+0 0x0.00727c6a5f974p-1022 0x0p+0 0x1p+53 0x1p+53 nan 0x0p+0 0x1.206d17eb5adp+2
           nan nan 0x1.921fb54442d18p+2 0x1.921fb54442d18p+2 0x1.21fb54442d18p-2 0x1.921fb54442d18p+2 0x1.921fb54442d18p+2 0x0p+0 0x0.0073021457644p-1022 0x0p+0 0x1.921fb54442d18p+2 0x1.921fb54442d18p+2 nan 0x1.921fb54442d18p+2 0x0p+0
           |}]

(* Exact ties for values outside the exact integer paths below (n >= 2^64),
   where the digits come from toExponential/toFixed *)
let%expect_test "exact ties, large expansions" =
  p "%.19e" (ldexp 1. (-30));
  p "%.29f" (ldexp 1. (-30));
  p "%.20g" (ldexp 1. (-30));
  p "%.1e" 1.25e20;
  p "%.2g" 1.25e20;
  [%expect
    {|
           9.3132257461547851562e-10
           0.00000000093132257461547851562
           9.3132257461547851562e-10
           1.2e+20
           1.2e+20
           |}]

(* Values whose decimal expansion n * 10^-k has n < 2^64 are formatted with
   integer arithmetic in the Wasm runtime. *)
let%expect_test "short exact expansions" =
  let l =
    [ 0.
    ; -0.
    ; 4095.
    ; 0.5
    ; -0.25
    ; 999.5
    ; 0.4
    ; 18446744073709549568.
    ; 9223372036854775808.
    ; 18446744073709551616.
    ; ldexp 1. (-27)
    ; ldexp 3. (-28)
    ; 1e-5
    ; 123456789012.5
    ]
  in
  List.iter
    (fun x ->
      Printf.printf
        "%s %g %.0f %.1f %.3e %+.0e % .3g %.12g %.20g %.30f\n"
        (string_of_float x)
        x
        x
        x
        x
        x
        x
        x
        x
        x)
    l;
  [%expect
    {|
           0. 0 0 0.0 0.000e+00 +0e+00  0 0 0 0.000000000000000000000000000000
           -0. -0 -0 -0.0 -0.000e+00 -0e+00 -0 -0 -0 -0.000000000000000000000000000000
           4095. 4095 4095 4095.0 4.095e+03 +4e+03  4.1e+03 4095 4095 4095.000000000000000000000000000000
           0.5 0.5 0 0.5 5.000e-01 +5e-01  0.5 0.5 0.5 0.500000000000000000000000000000
           -0.25 -0.25 -0 -0.2 -2.500e-01 -2e-01 -0.25 -0.25 -0.25 -0.250000000000000000000000000000
           999.5 999.5 1000 999.5 9.995e+02 +1e+03  1e+03 999.5 999.5 999.500000000000000000000000000000
           0.4 0.4 0 0.4 4.000e-01 +4e-01  0.4 0.4 0.4000000000000000222 0.400000000000000022204460492503
           1.84467440737e+19 1.84467e+19 18446744073709549568 18446744073709549568.0 1.845e+19 +2e+19  1.84e+19 1.84467440737e+19 18446744073709549568 18446744073709549568.000000000000000000000000000000
           9.22337203685e+18 9.22337e+18 9223372036854775808 9223372036854775808.0 9.223e+18 +9e+18  9.22e+18 9.22337203685e+18 9223372036854775808 9223372036854775808.000000000000000000000000000000
           1.84467440737e+19 1.84467e+19 18446744073709551616 18446744073709551616.0 1.845e+19 +2e+19  1.84e+19 1.84467440737e+19 18446744073709551616 18446744073709551616.000000000000000000000000000000
           7.45058059692e-09 7.45058e-09 0 0.0 7.451e-09 +7e-09  7.45e-09 7.45058059692e-09 7.450580596923828125e-09 0.000000007450580596923828125000
           1.11758708954e-08 1.11759e-08 0 0.0 1.118e-08 +1e-08  1.12e-08 1.11758708954e-08 1.1175870895385742188e-08 0.000000011175870895385742187500
           1e-05 1e-05 0 0.0 1.000e-05 +1e-05  1e-05 1e-05 1.0000000000000000818e-05 0.000010000000000000000818030539
           123456789012. 1.23457e+11 123456789012 123456789012.5 1.235e+11 +1e+11  1.23e+11 123456789012 123456789012.5 123456789012.500000000000000000000000000000
           |}]

(* Decimals with at most 19 significant digits, a significand below 2^53 and
   a small exponent are parsed in Wasm with a single multiplication or
   division. *)
let%expect_test "float_of_string fast path" =
  List.iter
    (fun s ->
      Printf.printf
        "%s %s\n"
        s
        (match float_of_string s with
        | f -> Printf.sprintf "%h" f
        | exception Failure _ -> "failure"))
    [ "0"
    ; "-0"
    ; "+0.000"
    ; "000123.4500"
    ; "1e22"
    ; "1e23"
    ; "9007199254740992"
    ; "9007199254740993"
    ; "1234567890123456789"
    ; "12345678901234567890"
    ; "123e-22"
    ; "123e-23"
    ; "1e37"
    ; "9007199254740991e15"
    ; "9007199254740991e16"
    ; "811657.0169439E38"
    ; "1.5e"
    ; "1.5e+"
    ; "."
    ; "e5"
    ; ".5"
    ; "5."
    ; "1_000.5"
    ; "0e999999999"
    ; "1e-999999999"
    ; "1e999999999"
    ];
  [%expect
    {|
           0 0x0p+0
           -0 -0x0p+0
           +0.000 0x0p+0
           000123.4500 0x1.edccccccccccdp+6
           1e22 0x1.0f0cf064dd592p+73
           1e23 0x1.52d02c7e14af6p+76
           9007199254740992 0x1p+53
           9007199254740993 0x1p+53
           1234567890123456789 0x1.12210f47de981p+60
           12345678901234567890 0x1.56a95319d63e1p+63
           123e-22 0x1.d0ae4cf767531p-67
           123e-23 0x1.73bea3f91f75ap-70
           1e37 0x1.e17b84357691bp+122
           9007199254740991e15 0x1.c6bf52633ffffp+102
           9007199254740991e16 0x1.1c37937e07fffp+106
           811657.0169439E38 0x1.d1de479f8578ep+145
           1.5e failure
           1.5e+ failure
           . failure
           e5 failure
           .5 0x1p-1
           5. 0x1.4p+2
           1_000.5 0x1.f44p+9
           0e999999999 0x0p+0
           1e-999999999 0x0p+0
           1e999999999 infinity
           |}]

(* hypot is implemented in the Wasm runtime. The operands go through
   [Sys.opaque_identity] to prevent constant folding. *)
let hypot x y = Float.hypot (Sys.opaque_identity x) (Sys.opaque_identity y)

let%expect_test "hypot, special values" =
  let l = [ 0.; -0.; 1.; -1.; 5e-324; max_float; infinity; neg_infinity; nan ] in
  List.iter
    (fun x ->
      List.iter
        (fun y ->
          let r = hypot x y in
          if Float.is_nan r then print_string " nan" else Printf.printf " %.12g" r)
        l;
      print_newline ())
    l;
  [%expect
    {|
           0 0 1 1 4.94065645841e-324 1.79769313486e+308 inf inf nan
           0 0 1 1 4.94065645841e-324 1.79769313486e+308 inf inf nan
           1 1 1.41421356237 1.41421356237 1 1.79769313486e+308 inf inf nan
           1 1 1.41421356237 1.41421356237 1 1.79769313486e+308 inf inf nan
           4.94065645841e-324 4.94065645841e-324 1 1 4.94065645841e-324 1.79769313486e+308 inf inf nan
           1.79769313486e+308 1.79769313486e+308 1.79769313486e+308 1.79769313486e+308 1.79769313486e+308 inf inf inf nan
           inf inf inf inf inf inf inf inf inf
           inf inf inf inf inf inf inf inf inf
           nan nan nan nan nan nan inf inf nan
           |}]

(* Pythagorean triples, scaled over the whole range: the result is exact,
   except when it is subnormal. JavaScript's Math.hypot may be off by one or
   two ulps, hence the tolerance. *)
let%expect_test "hypot, scaled triples" =
  let failures = ref 0 in
  let check x y z =
    let r = hypot x y in
    if not (Float.abs (r -. z) <= z *. 0x1p-51)
    then (
      incr failures;
      Printf.printf "hypot %h %h = %h instead of %h\n" x y r z)
  in
  List.iter
    (fun (a, b, c) ->
      for e = -1074 to 1000 do
        let s x = ldexp x e in
        check (s a) (s b) (s c);
        check (s (-.b)) (s a) (s c)
      done)
    [ 3., 4., 5.; 5., 12., 13.; 20., 21., 29.; 1023., 64., 1025.; 693., 1924., 2045. ];
  (* One operand much larger than the other *)
  for e = -1074 to 1023 do
    let x = ldexp 1. e in
    check x 0. x;
    check 0. x x;
    if e > -1000 then check x (ldexp 1. (e - 70)) x;
    if e > -1000 then check (ldexp 1. (e - 30)) x x
  done;
  Printf.printf "%d failures\n" !failures;
  [%expect {| 0 failures |}]
