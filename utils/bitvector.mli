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

(** Mutable sets of small non-negative integers, of fixed capacity,
    represented as bit vectors. *)

type t
(** The type of sets of integers between [0] and [capacity - 1]. *)

val create : int -> t
(** [create n] is an empty set of capacity [n]: it can hold the integers
    from [0] to [n - 1].  It uses [n] bits of memory.

    @raise Invalid_argument if [n] is negative. *)

val capacity : t -> int
(** The capacity the set was created with. *)

val mem : t -> int -> bool
(** [mem s i] is [true] if and only if [i] is in [s].

    @raise Invalid_argument if [i] is not between [0] and
    [capacity s - 1]. *)

val add : t -> int -> unit
(** [add s i] adds [i] to [s].

    @raise Invalid_argument if [i] is not between [0] and
    [capacity s - 1]. *)

val remove : t -> int -> unit
(** [remove s i] removes [i] from [s].

    @raise Invalid_argument if [i] is not between [0] and
    [capacity s - 1]. *)

val clear : t -> unit
(** Remove all the elements of the set. *)
