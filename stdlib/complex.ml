(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2002 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Complex numbers *)

type t = { re: float; im: float }

let zero = { re = 0.0; im = 0.0 }
let one = { re = 1.0; im = 0.0 }
let i = { re = 0.0; im = 1.0 }

let add x y = { re = x.re +. y.re; im = x.im +. y.im }

let sub x y = { re = x.re -. y.re; im = x.im -. y.im }

let neg x = { re = -. x.re; im = -. x.im }

let conj x = { re = x.re; im = -. x.im }

let mul x y = { re = x.re *. y.re -. x.im *. y.im;
                im = x.re *. y.im +. x.im *. y.re }

(* [smith_re a b c d] and [smith_im a b c d] are [(a + bi) / (c + di)] by
   Smith's method, Algorithm 116 in CACM 5(8), 1962, for [|c| >= |d|]
   and for [|c| < |d|].  The method fails when an intermediate result
   overflows or loses precision to underflow, even if the quotient is
   representable. *)
let[@inline] smith_re a b c d =
  let r = d /. c in
  let den = c +. r *. d in
  { re = (a +. r *. b) /. den; im = (b -. r *. a) /. den }

let[@inline] smith_im a b c d =
  let r = c /. d in
  let den = d +. r *. c in
  { re = (r *. a +. b) /. den; im = (r *. b -. a) /. den }

(* [smith_is_safe n hi lo] is [true] only if Smith's method does not
   fail for a dividend [a + bi] with [n = |a| + |b|] and a divisor whose
   components have the absolute values [hi >= lo].  With a real or
   purely imaginary divisor the method amounts to two real divisions,
   and with a zero dividend both numerators are zero.  Otherwise no sum
   overflows if [n] and [hi] are at most [max_float /. 2.], and no
   intermediate result loses precision to underflow if [n], [hi] and
   [lo /. hi] are at least 2^-510. *)
let[@inline] smith_is_safe n hi lo =
  (n >= 0x1p-510 && n <= 0x1.fffffffffffffp+1022
   && hi >= 0x1p-510 && hi <= 0x1.fffffffffffffp+1022
   && lo >= 0x1p-510 *. hi)
  || lo = 0.0 || n = 0.0

(* [div_scaled a b c d] is [(a + bi) / (c + di)] for [|c| >= |d|], by
   Smith's method on operands scaled by powers of two.  It is used where
   the method itself would fail.  The larger component of each operand
   is brought into [2^1020, 2^1021).  The scaling is exact, except for
   components too small to affect the quotient. *)
let div_scaled a b c d =
  let mx = Float.max (abs_float a) (abs_float b)
  and my = Float.max (abs_float c) (abs_float d) in
  (* A zero, infinite or NaN operand cannot be scaled and is left to
     Smith's method. *)
  if mx > 0.0 && mx < infinity && my > 0.0 && my < infinity then begin
    let (_, ex) = frexp mx and (_, ey) = frexp my in
    let a = ldexp a (1021 - ex) and b = ldexp b (1021 - ex)
    and c = ldexp c (1021 - ey) and d = ldexp d (1021 - ey) in
    (* The ratio [d /. c] may underflow, so [r] is this ratio divided by
       [s].  Each product with [r] takes its other factor times [s].
       The denominator is multiplied by [s] as well, which keeps a small
       numerator from making the quotients underflow, and [e] accounts
       for it. *)
    let s = 0x1p-1000 in
    let r = d /. (c *. s) in
    let den = (c +. r *. (d *. s)) *. s in
    let e = ex - ey - 1000 in
    { re = ldexp ((a +. r *. (b *. s)) /. den) e;
      im = ldexp ((b -. r *. (a *. s)) /. den) e }
  end else smith_re a b c d

let div x y =
  let a = x.re and b = x.im and c = y.re and d = y.im in
  let ac = abs_float c and ad = abs_float d in
  let n = abs_float a +. abs_float b in
  if ac >= ad then
    if smith_is_safe n ac ad then smith_re a b c d else div_scaled a b c d
  else
    if smith_is_safe n ad ac then smith_im a b c d
    else
      (* Multiplying both operands by [-i] leaves the quotient unchanged
         and makes the real part of the divisor the larger one. *)
      div_scaled b (-. a) d (-. c)

let inv x = div one x

let norm2 x = x.re *. x.re +. x.im *. x.im

let norm x = Float.hypot x.re x.im

let arg x = atan2 x.im x.re

let polar n a = { re = cos a *. n; im = sin a *. n }

let sqrt x =
  if x.re = 0.0 && x.im = 0.0 then { re = 0.0; im = 0.0 }
  else begin
    let r = abs_float x.re and i = abs_float x.im in
    let w =
      if r >= i then begin
        let q = i /. r in
        sqrt(r) *. sqrt(0.5 *. (1.0 +. sqrt(1.0 +. q *. q)))
      end else begin
        let q = r /. i in
        sqrt(i) *. sqrt(0.5 *. (q +. sqrt(1.0 +. q *. q)))
      end in
    if x.re >= 0.0
    then { re = w;  im = 0.5 *. x.im /. w }
    else { re = 0.5 *. i /. w;  im = if x.im >= 0.0 then w else -. w }
  end

let exp x =
  let e = exp x.re in { re = e *. cos x.im; im = e *. sin x.im }

let log x = { re = log (norm x); im = atan2 x.im x.re }

let pow x y =
  let zero_base = x.re = 0.0 && x.im = 0.0 in
  if zero_base
     && ((y.re = 0.0 && y.im = 0.0)
         || (y.re > 0.0 && Float.is_finite y.im))
  then
    if y.re = 0.0 then one else zero
  else exp (mul y (log x))
