(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Damien Doligez, projet Para, INRIA Rocquencourt            *)
(*                                                                        *)
(*   Copyright 1997 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Internals of forcing lazy values. *)

type 'a t = 'a lazy_t

exception Undefined

(* [update_to_forcing blk] tries to update a [blk] with [lazy_tag] to
   [forcing_tag] using compare-and-swap (CAS), taking care to handle concurrent
   marking of the header word by a concurrent GC thread. Returns [0] if the
   CAS is successful. If the CAS fails, then the tag was observed to be
   something other than [lazy_tag] due to a concurrent mutator. In this case,
   the function returns [1]. *)
external update_to_forcing : Obj.t -> int =
  "caml_lazy_update_to_forcing" [@@noalloc]

(* [reset_to_lazy blk] expects [blk] to be a lazy object with [Obj.forcing_tag]
   and updates the tag to [Obj.lazy_tag], taking care to handle concurrent
   marking of this object's header by a concurrent GC thread. *)
external reset_to_lazy : Obj.t -> unit = "caml_lazy_reset_to_lazy" [@@noalloc]

(* [update_to_forward blk] expects [blk] to be a lazy object with
   [Obj.forcing_tag] and updates the tag to [Obj.forward_tag], taking care to
   handle concurrent marking of this object's header by a concurrent GC thread.
 *)
external update_to_forward : Obj.t -> unit =
  "caml_lazy_update_to_forward" [@@noalloc]

external reraise : exn -> 'a = "%reraise"

(* The tag of [blk] may be other than [lazy_tag] due to concurrent forcing.
   Bytecode checks for signals at every function call, so the update to
   [forcing_tag] and the trap that undoes it are in the same function. *)
let do_force_block blk =
  let b = Obj.repr blk in
  if update_to_forcing b <> 0 then raise Undefined;
  let f = Obj.field b 0 in
  let t = Obj.tag f in
  (* Not a closure: the exception raised by an earlier force *)
  if t <> Obj.closure_tag && t <> Obj.infix_tag then begin
    reset_to_lazy b;
    reraise (Obj.obj f : exn)
  end;
  Obj.set_field b 0 (Obj.repr ()); (* Release the closure *)
  match (Obj.obj f : unit -> 'arg) () with
  | result ->
    Obj.set_field b 0 (Obj.repr result);
    update_to_forward b;
    result
  | exception e ->
    Obj.set_field b 0 (Obj.repr e);
    reset_to_lazy b;
    raise e

(* The tag of [blk] may be other than [lazy_tag] due to concurrent forcing. *)
let do_force_val_block blk =
  let b = Obj.repr blk in
  if update_to_forcing b <> 0 then raise Undefined;
  let f = Obj.field b 0 in
  let t = Obj.tag f in
  (* Not a closure: the exception raised by an earlier force *)
  if t <> Obj.closure_tag && t <> Obj.infix_tag then begin
    reset_to_lazy b;
    reraise (Obj.obj f : exn)
  end;
  Obj.set_field b 0 (Obj.repr ()); (* Release the closure *)
  let result = (Obj.obj f : unit -> 'arg) () in
  Obj.set_field b 0 (Obj.repr result);
  update_to_forward b;
  result

(* Called by [force_gen]. The tag of [blk] may be other than [lazy_tag]
   due to concurrent forcing of lazy values. *)
let force_gen_lazy_block ~only_val (blk : 'arg lazy_t) =
  if only_val then do_force_val_block blk else do_force_block blk

(* used in the %lazy_force primitive *)
let force_lazy_block blk = do_force_block blk

(* [force_gen ~only_val:false] is not used, since [Lazy.force] is
   declared as a primitive whose code inlines the tag tests of its
   argument, except when afl instrumentation is turned on. *)
let force_gen ~only_val (lzv : 'arg lazy_t) =
  (* Using [Sys.opaque_identity] prevents two potential problems:
     - If the value is known to have Forward_tag, then it could have been
       shortcut during GC, so that information must be forgotten (see GPR#713
       and issue #7301). This is not an issue here at the moment since
       [Obj.tag] is not simplified by the compiler, and GPR#713 also
       ensures that no value will be known to have Forward_tag.
     - If the value is known to be immutable, then if the compiler
       cannot prove that the last branch is not taken it will issue a
       warning 59 (modification of an immutable value) *)
  let lzv = Sys.opaque_identity lzv in
  let x = Obj.repr lzv in
  (* START no safe points. If a GC occurs here, then the object [x] may be
     short-circuited, and getting the first field of [x] would get us the wrong
     value. Luckily, the compiler does not insert GC safe points at this place,
     so it is ok. *)
  let t = Obj.tag x in
  if t = Obj.forward_tag then
    (Obj.obj (Obj.field x 0) : 'arg)
  (* END no safe points *)
  else if t = Obj.forcing_tag then raise Undefined
  else if t <> Obj.lazy_tag then (Obj.obj x : 'arg)
  else force_gen_lazy_block ~only_val lzv

(* If [lzv] is already forced, then [indirect lzv] is [lzv].
   Otherwise it returns a fresh thunk that, when forced, will force [lzv].

   This provides a way to copy/move [lzv] that works correctly even if
   [lzv] is being forced concurrently.
*)
let indirect (lzv : 'arg lazy_t) =
  (* Sys.opaque_identity: see [force_gen] comment above. *)
  let lzv = Sys.opaque_identity lzv in
  let x = Obj.repr lzv in
  let t = Obj.tag x in
  if t = Obj.lazy_tag || t = Obj.forcing_tag
  then lazy (force_lazy_block lzv)
  else lzv
