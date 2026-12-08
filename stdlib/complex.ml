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

(* [div_smith x y] is [x / y] by Smith's method, Algorithm 116 in
   CACM 5(8), 1962.  The method fails when an intermediate result
   overflows or loses precision to underflow, even if the quotient is
   representable. *)
let[@inline] div_smith x y =
  if abs_float y.re >= abs_float y.im then
    let r = y.im /. y.re in
    let d = y.re +. r *. y.im in
    { re = (x.re +. r *. x.im) /. d;
      im = (x.im -. r *. x.re) /. d }
  else
    let r = y.re /. y.im in
    let d = y.im +. r *. y.re in
    { re = (r *. x.re +. x.im) /. d;
      im = (r *. x.im -. x.re) /. d }

(* [scaled_quotient n d k] is [n /. d *. 2^k], computed without
   intermediate overflow or underflow. *)
let scaled_quotient n d k =
  let (mn, en) = frexp n and (md, ed) = frexp d in
  ldexp (mn /. md) (en - ed + k)

(* [div_scaled x y] is [x / y] for operands outside the range of
   [div_smith], after M. Baudin and R. L. Smith, "A Robust Complex
   Division in Scilab", arXiv:1210.4539.  Finite nonzero operands are
   scaled by powers of two so that the larger component of each lies in
   [2^1020, 2^1021), and the quotient is scaled back by the difference
   of the exponents.  The scaling is exact, except for components too
   small to affect the quotient. *)
let div_scaled x y =
  let mx = Float.max (abs_float x.re) (abs_float x.im)
  and my = Float.max (abs_float y.re) (abs_float y.im) in
  (* Scaling does not apply to a zero, infinite or NaN operand. *)
  if not (mx > 0.0 && mx < infinity && my > 0.0 && my < infinity) then
    div_smith x y
  else begin
    let (_, ex) = frexp mx and (_, ey) = frexp my in
    let a = ldexp x.re (1021 - ex) and b = ldexp x.im (1021 - ex)
    and c = ldexp y.re (1021 - ey) and d = ldexp y.im (1021 - ey) in
    (* Both operands are multiplied by [-i] if needed, which leaves the
       quotient unchanged and gives [|c| >= |d|]. *)
    let (a, b, c, d) =
      if abs_float c >= abs_float d then (a, b, c, d) else (b, -. a, d, -. c)
    in
    let r = d /. c in
    let den = c +. r *. d in
    (* If [r] has underflowed, each product [r *. v] is computed as
       [d *. (v /. c)]. *)
    let (re, im) =
      if abs_float r >= min_float then (a +. r *. b, b -. r *. a)
      else (a +. d *. (b /. c), b -. d *. (a /. c)) in
    { re = scaled_quotient re den (ex - ey);
      im = scaled_quotient im den (ex - ey) }
  end

let div x y =
  let yr = abs_float y.re and yi = abs_float y.im in
  let nx = abs_float x.re +. abs_float x.im and ny = yr +. yi in
  (* If [y] is real or purely imaginary, Smith's method amounts to two
     real divisions.  Otherwise, no sum overflows if [nx] and [ny] are
     at most [max_float /. 2.], and no intermediate result loses
     precision to underflow if [nx], [ny] and the ratio of the
     components of [y] are at least 2^-510. *)
  if yr = 0.0 || yi = 0.0
     || (nx >= 0x1p-510 && nx <= 0x1.fffffffffffffp+1022
         && ny >= 0x1p-510 && ny <= 0x1.fffffffffffffp+1022
         && yr >= 0x1p-510 *. yi && yi >= 0x1p-510 *. yr)
  then div_smith x y
  else div_scaled x y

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
