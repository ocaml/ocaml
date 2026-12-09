(* TEST *)

(* [Complex.div] and [Complex.inv] are tested on operands for which
   Smith's method overflows or underflows although the quotient is
   representable. *)

open Complex

let c re im = { re; im }
let scale k z = c (ldexp z.re k) (ldexp z.im k)

(* [close u v] is [true] if [u] is [v] up to a relative error of 2^-48
   plus the smallest subnormal number.  An infinite [v] is close only to
   itself.  The last bits of a quotient depend on the platform, which
   may contract a multiplication and an addition or compute in extended
   precision, and a subnormal quotient is rounded twice. *)
let close u v =
  u = v
  || (Float.is_finite v
      && abs_float (u -. v) <= 0x1p-48 *. abs_float v +. 0x1p-1074)

let to_string z = Printf.sprintf "(%h, %h)" z.re z.im

let check name got want =
  if not (close got.re want.re && close got.im want.im) then
    failwith
      (Printf.sprintf "%s: got %s, expected %s"
         name (to_string got) (to_string want))

let test_div x y want =
  check (Printf.sprintf "div %s %s" (to_string x) (to_string y)) (div x y) want

let test_inv x want =
  check (Printf.sprintf "inv %s" (to_string x)) (inv x) want

(* The operands are the ten hard divisions of M. Baudin and R. L. Smith,
   "A Robust Complex Division in Scilab", arXiv:1210.4539. *)
let () =
  test_div (c 1. 1.) (c 1. 0x1p1023) (c 0x1p-1023 (-0x1p-1023));
  test_div (c 1. 1.) (c 0x1p-1023 0x1p-1023) (c 0x1p1023 0.);
  test_div (c 0x1p1023 0x1p-1023) (c 0x1p677 0x1p-677)
    (c 0x1p346 (-0x1p-1008));
  test_div (c 0x1p1023 0x1p1023) (c 1. 1.) (c 0x1p1023 0.);
  test_div (c 0x1p1020 0x1p-844) (c 0x1p656 0x1p-780)
    (c 0x1p364 (-0x1p-1072));
  test_div (c 0x1p-71 0x1p1021) (c 0x1p1001 0x1p-323)
    (c 0x1p-1072 0x1p20);
  test_div (c 0x1p-347 0x1p-54) (c 0x1p-1037 0x1p-1058)
    (c 0x1.ffffffffff8p961 0x1.ffffffffff8p982);
  test_div (c 0x1p-1074 0x1p-1074) (c 0x1p-1073 0x1p-1074) (c 0.6 0.2);
  test_div (c 0x1p1015 0x1p-989) (c 0x1p1023 0x1p1023)
    (c 0x1p-9 (-0x1p-9));
  test_div (c 0x1p-622 0x1p-1071) (c 0x1p-343 0x1p-798)
    (c 0x1p-279 0x1.f8p-729)

(* The ratio of the components of the divisor underflows, or its
   product with a component of the dividend does. *)
let () =
  test_div (c 0. 0x1p1000) (c 0x3p600 0x1p-470)
    (c 0x1.c71c71c71c71cp-674 0x1.5555555555555p398);
  test_div (c 0. 0x1p-600) (c 0x1p-400 0x1p-900) (c 0x1p-700 0x1p-200)

(* The operands are subnormal. *)
let () =
  test_div (c 0x3p-1074 0x5p-1074) (c 0x7p-1074 0x3p-1074)
    (c (18. /. 29.) (13. /. 29.))

(* The operands are close to overflow. *)
let () =
  let z = c max_float max_float in
  test_div z z one;
  test_div z (c 1. 1.) (c max_float 0.);
  test_div (c 1e308 0.) (c 1e308 1e308) (c 0.5 (-0.5));
  test_inv z (c 0x1p-1025 (-0x1p-1025));
  (* The quotient itself overflows. *)
  test_div z (c 0.25 0.25) (c infinity 0.)

(* The exact real part is 11/277 of an ulp below max_float.  The error
   of Smith's method can take it to infinity. *)
let () =
  let x = c (Float.pred 3.5) (-. (Float.pred 2.25)) in
  let y = c (ldexp 23. (-1027)) (ldexp 5. (-1027)) in
  assert ((div x y).re >= Float.pred max_float);
  assert ((div (scale 513 x) (scale 513 y)).re >= Float.pred max_float);
  (* The real part is max_float plus the imaginary part of the dividend.
     A quarter of an ulp of max_float is rounded away and half an ulp
     rounds to infinity.  Closer to half an ulp, a platform that computes
     in extended precision rounds twice and also gives infinity. *)
  let real b = (div (c max_float b) (c 0.5 0.5)).re in
  assert (real 0x1p969 = max_float);
  assert (real 0x1p970 = infinity)

(* The ratio of the components of the divisor is exactly 2^-1023, and
   the numerator of the imaginary part cancels almost entirely. *)
let () =
  let x = c 0x1p1023 (Float.pred 1.) in
  let y = c 49. (ldexp 49. (-1023)) in
  assert (close (div x y).im (-0x1.4e5e0a72f0539p-59))

(* The exact real parts are close to a subnormal midpoint and round to
   t.  The computed ones are at most one unit away. *)
let () =
  let t = 0x1p-1074 in
  assert (close (div (c 0x0.e800000000001p-1022 0x0.18p-1022)
                     (c 0x1p48 0x7p48)).re t);
  assert (close (div (c 0x1.8000000000004p-51 0.)
                     (c 0x1.0000000000003p1023 t)).re t);
  assert (close (div (c t t) (c 2. t)).re t);
  (* The exact real parts are t/2, -t/2 and 3t/2. *)
  let real a = (div (c a a) (c 2. 2.)).re in
  let neg = real (-. t) in
  assert (close (real t) 0. && close neg 0. && Float.sign_bit neg);
  assert (close (real (3. *. t)) (2. *. t))

(* The quotient of a subnormal number by itself is one, up to the
   cancellation error of Smith's method. *)
let () =
  let t = 0x1p-1074 in
  let z = c (22. *. t) (15. *. t) in
  assert (norm (sub (div z z) one) <= 0x1p-50)

(* Scaling both operands by a power of two leaves the quotient
   unchanged.  The quotient of 3 - 5i by 7 + 2i is (11 - 41i) / 53. *)
let () =
  List.iter (fun k ->
    test_div (scale k (c 3. (-5.))) (scale k (c 7. 2.))
      (c (11. /. 53.) (-41. /. 53.))
  ) [-1070; -1040; -1000; -600; 0; 600; 1000; 1020]

(* Division by a real or purely imaginary number is exact, whatever the
   magnitude of the dividend. *)
let () =
  let x = c max_float 0x1p-1074 in
  assert (div x one = x);
  assert (div x i = c 0x1p-1074 (-. max_float))

(* A zero dividend and an infinite divisor give zero, and the inverse
   of zero is NaN. *)
let () =
  test_div zero (c 1. 2.) zero;
  test_div one (c infinity 1.) zero;
  let z = div (c infinity 1.) one in
  assert (z.re = infinity && Float.is_nan z.im);
  let z = inv zero in
  assert (Float.is_nan z.re && Float.is_nan z.im)
