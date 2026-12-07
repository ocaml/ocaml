(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                              Hugo Heuzard                              *)
(*                                                                        *)
(*   Copyright 2026 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* The set is a byte string holding one bit per element: element [i] is
   in the set if bit [i mod 8] of byte [i / 8] is set. *)
type t =
  { capacity : int;
    bits : Bytes.t }

let create capacity =
  if capacity < 0 then invalid_arg "Bitvector.create";
  { capacity; bits = Bytes.make ((capacity + 7) lsr 3) '\000' }

let capacity t = t.capacity

let[@inline] check t i =
  if i < 0 || i >= t.capacity then invalid_arg "Bitvector: index out of bounds"

let[@inline] byte t i = Char.code (Bytes.unsafe_get t.bits (i lsr 3))

let[@inline] set_byte t i b =
  Bytes.unsafe_set t.bits (i lsr 3) (Char.unsafe_chr b)

let[@inline] mask i = 1 lsl (i land 7)

let[@inline] mem t i =
  check t i;
  byte t i land mask i <> 0

let[@inline] add t i =
  check t i;
  set_byte t i (byte t i lor mask i)

let[@inline] remove t i =
  check t i;
  set_byte t i (byte t i land lnot (mask i))

let clear t = Bytes.fill t.bits 0 (Bytes.length t.bits) '\000'
