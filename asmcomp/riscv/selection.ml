# 2 "asmcomp/riscv/selection.ml"
(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                Nicolas Ojeda Bar <n.oje.bar@gmail.com>                 *)
(*                                                                        *)
(*   Copyright 2016 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Instruction selection for the RISC-V processor *)

open Cmm
open Arch
open Mach

(* If you update [inline_ops], you may need to update [is_simple_expr] and/or
   [effects_of], below. *)
let inline_ops = [ "sqrt"; "caml_fma" ]

(* Instruction selection *)

class selector = object (self)

inherit Selectgen.selector_generic as super

(* RISC-V does not support immediate operands for comparison operators *)
method is_immediate_test _cmp _n = false

method! is_immediate op n =
  match op with
  | Iadd | Iand | Ior | Ixor -> is_immediate n
  (* sub immediate is turned into add immediate opposite *)
  | Isub -> is_immediate (-n)
  | _ -> super#is_immediate op n

method! is_simple_expr = function
  (* inlined floating-point ops are simple if their arguments are *)
  | Cop(Cextcall (fn, _, _, _), args, _) when List.mem fn inline_ops ->
      List.for_all self#is_simple_expr args
  | e -> super#is_simple_expr e

method! effects_of e =
  match e with
  | Cop(Cextcall (fn, _, _, _), args, _) when List.mem fn inline_ops ->
      Selectgen.Effect_and_coeffect.join_list_map args self#effects_of
  | e -> super#effects_of e

method select_addressing _ = function
  | Cop(Cadda, [arg; Cconst_int (n, _)], _) when is_immediate n ->
      (Iindexed n, arg)
  | Cop(Cadda, [arg1; Cop(Caddi, [arg2; Cconst_int (n, _)], _)], dbg)
    when is_immediate n ->
      (Iindexed n, Cop(Caddi, [arg1; arg2], dbg))
  | arg ->
      (Iindexed 0, arg)

method! select_operation op args dbg =
  match (op, args) with
  (* Recognize the fused multiply-add instructions: a * b + c *)
  | (Caddf, [Cop(Cmulf, [arg1; arg2], _); arg3])
  | (Caddf, [arg3; Cop(Cmulf, [arg1; arg2], _)]) ->
      (Ispecific (Imultaddf { negate_product = false; negate_addend = false }),
       [arg1; arg2; arg3])
  (* a * b - c *)
  | (Csubf, [Cop(Cmulf, [arg1; arg2], _); arg3]) ->
      (Ispecific (Imultaddf { negate_product = false; negate_addend = true }),
       [arg1; arg2; arg3])
  (* -(a * b) + c *)
  | (Csubf, [arg3; Cop(Cmulf, [arg1; arg2], _)])
  | (Caddf, [Cop(Cnegf, [Cop(Cmulf, [arg1; arg2], _)], _); arg3])
  | (Caddf, [arg3; Cop(Cnegf, [Cop(Cmulf, [arg1; arg2], _)], _)]) ->
      (Ispecific (Imultaddf { negate_product = true; negate_addend = false }),
       [arg1; arg2; arg3])
  (* -(a * b) - c *)
  | (Csubf, [Cop(Cnegf, [Cop(Cmulf, [arg1; arg2], _)], _); arg3]) ->
      (Ispecific (Imultaddf { negate_product = true; negate_addend = true }),
       [arg1; arg2; arg3])
  (* Recognize square root *)
  | (Cextcall("sqrt", _, _, _), [arg]) ->
      (Ispecific Isqrtf, [arg])
  (* Only the unboxed [Float.fma] passes floats in registers, hence the
     argument types. *)
  | (Cextcall("caml_fma", _, [XFloat; XFloat; XFloat], false),
     [arg1; arg2; arg3]) ->
      (Ispecific (Imultaddf { negate_product = false; negate_addend = false }),
       [arg1; arg2; arg3])
  | (Cstore (Word_int | Word_val as memory_chunk, Assignment), [arg1; arg2]) ->
      (* Use trivial addressing mode for non-initializing stores *)
      (Istore (memory_chunk, Iindexed 0, true), [arg2; arg1])
  | _ ->
      super#select_operation op args dbg

end

let fundecl ~future_funcnames f =
  (new selector)#emit_fundecl ~future_funcnames f
