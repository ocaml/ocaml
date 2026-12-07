(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Construction of the interference graph.
   Annotate pseudoregs with interference lists and preference lists. *)

(* The edges of the interference graph: a set of unordered pairs of
   register stamps.  A pair is identified by its index in the enumeration
   of all pairs.  The indices below the capacity of a bit vector are stored
   there; the others go to a hash set.  The bit vector is bounded so that it
   stays small: it would otherwise be quadratic in the number of
   registers. *)
module Edge_set = struct
  type t =
    { dense : Bitvector.t;
      sparse : unit Numbers.Int.Tbl.t }

  (* The pairs of stamps below this bound are stored in the bit vector,
     which then takes at most 64 kilobytes. *)
  let max_dense_stamps = 1024

  (* The index of the pair [i], [j], which must be different and
     non-negative: the pairs are ordered by their larger element, then by
     their smaller one. *)
  let[@inline] index i j =
    let lo, hi = if i < j then i, j else j, i in
    hi * (hi - 1) / 2 + lo

  (* [index] does not overflow on stamps below this bound. *)
  let max_stamps = 1 lsl ((Sys.int_size - 1) / 2)

  let create num_stamps =
    if num_stamps > max_stamps then
      Misc.fatal_error "Interf.build_graph: too many registers";
    let size = Int.min num_stamps max_dense_stamps in
    (* The pairs of stamps below [size] are exactly those that come
       before the first pair involving [size], which is [0], [size]. *)
    { dense = Bitvector.create (index 0 size);
      sparse = Numbers.Int.Tbl.create 16 }

  let mem edges i j =
    let k = index i j in
    if k < Bitvector.capacity edges.dense then
      Bitvector.mem edges.dense k
    else
      Numbers.Int.Tbl.mem edges.sparse k

  (* Add the edge between [i] and [j], which must be different.
     Return [false] if it was already present. *)
  let add edges i j =
    let k = index i j in
    if k < Bitvector.capacity edges.dense then
      not (Bitvector.mem edges.dense k) &&
      (Bitvector.add edges.dense k; true)
    else
      not (Numbers.Int.Tbl.mem edges.sparse k) &&
      (Numbers.Int.Tbl.add edges.sparse k (); true)
end

open Reg
open Mach

let build_graph fundecl =

  (* The interference graph is represented in two ways:
     - by adjacency lists for each register
     - by the set of its edges (see [Edge_set]) *)

  let edges = Edge_set.create (Reg.num_registers()) in

  (* Record an interference between two registers *)
  let add_interf ri rj =
    if Proc.register_class ri = Proc.register_class rj then begin
      let i = ri.stamp and j = rj.stamp in
      if i <> j then begin
        if Edge_set.add edges i j then begin
          if ri.loc = Unknown then begin
            ri.interf <- rj :: ri.interf;
            if not rj.spill then ri.degree <- ri.degree + 1
          end;
          if rj.loc = Unknown then begin
            rj.interf <- ri :: rj.interf;
            if not ri.spill then rj.degree <- rj.degree + 1
          end
        end
      end
    end in

  (* Record interferences between a register array and a set of registers *)
  let add_interf_set v s =
    for i = 0 to Array.length v - 1 do
      let r1 = v.(i) in
      Reg.Set.iter (add_interf r1) s
    done in

  (* Record interferences between elements of an array *)
  let add_interf_self v =
    for i = 0 to Array.length v - 2 do
      let ri = v.(i) in
      for j = i+1 to Array.length v - 1 do
        add_interf ri v.(j)
      done
    done in

  (* Record interferences between the destination of a move and a set
     of live registers. Since the destination is equal to the source,
     do not add an interference between them if the source is still live
     afterwards. *)
  let add_interf_move src dst s =
    Reg.Set.iter (fun r -> if r.stamp <> src.stamp then add_interf dst r) s in

  (* Compute interferences *)

  let rec interf i =
    let destroyed = Proc.destroyed_at_oper i.desc in
    if Array.length destroyed > 0 then add_interf_set destroyed i.live;
    match i.desc with
      Iend -> ()
    | Ireturn -> ()
    | Iop(Imove | Ispill | Ireload) ->
        add_interf_move i.arg.(0) i.res.(0) i.live;
        interf i.next
    | Iop(Itailcall_ind) -> ()
    | Iop(Itailcall_imm _) -> ()
    | Iop(Iatomic_exchange | Iatomic_compare_exchange) ->
        (* Every result, including the amd64 scratch, must differ from every
           argument. The address in particular is still needed after the old
           value has been loaded, and an LL/SC loop re-reads all of them.
           Where a backend deliberately ties a result to an argument they are
           the same register by now, and add_interf ignores that. *)
        Array.iter
          (fun r -> Array.iter (fun a -> add_interf r a) i.arg)
          i.res;
        add_interf_set i.res i.live;
        add_interf_self i.res;
        interf i.next
    | Iop(Iatomic_fetch_add) ->
        (* result must differ from address and increment (LL/SC loop) *)
        add_interf i.res.(0) i.arg.(0);
        add_interf i.res.(0) i.arg.(1);
        add_interf_set i.res i.live;
        add_interf_self i.res;
        interf i.next
    | Iop _ ->
        add_interf_set i.res i.live;
        add_interf_self i.res;
        interf i.next
    | Iifthenelse(_tst, ifso, ifnot) ->
        interf ifso;
        interf ifnot;
        interf i.next
    | Iswitch(_index, cases) ->
        for i = 0 to Array.length cases - 1 do
          interf cases.(i)
        done;
        interf i.next
    | Icatch(_rec_flag, handlers, body) ->
        interf body;
        List.iter (fun (_, handler) -> interf handler) handlers;
        interf i.next
    | Iexit _ ->
        ()
    | Itrywith(body, handler) ->
        add_interf_set Proc.destroyed_at_raise handler.live;
        interf body; interf handler; interf i.next
    | Iraise _ -> () in

  (* Add a preference from one reg to another.
     Do not add anything if the two registers conflict,
     or if the source register already has a location,
     or if the two registers belong to different classes.
     (The last case can occur e.g. on Sparc when passing
      float arguments in integer registers, PR#6227.) *)

  let add_pref weight r1 r2 =
    let i = r1.stamp and j = r2.stamp in
    if i <> j
    && r1.loc = Unknown
    && Proc.register_class r1 = Proc.register_class r2
    && not (Edge_set.mem edges i j)
    then r1.prefer <- (r2, weight) :: r1.prefer
  in

  (* Add a mutual preference between two regs *)
  let add_mutual_pref weight r1 r2 =
    add_pref weight r1 r2; add_pref weight r2 r1 in

  (* Update the spill cost of the registers involved in an operation *)

  let add_spill_cost cost arg =
    for i = 0 to Array.length arg - 1 do
      let r = arg.(i) in r.spill_cost <- r.spill_cost + cost
    done in

  (* Compute preferences and spill costs *)

  let rec prefer weight i =
    assert (weight > 0);
    add_spill_cost weight i.arg;
    add_spill_cost weight i.res;
    match i.desc with
      Iend -> ()
    | Ireturn -> ()
    | Iop(Imove) ->
        add_mutual_pref weight i.arg.(0) i.res.(0);
        prefer weight i.next
    | Iop(Ispill) ->
        add_pref (weight / 4) i.arg.(0) i.res.(0);
        prefer weight i.next
    | Iop(Ireload) ->
        add_pref (weight / 4) i.res.(0) i.arg.(0);
        prefer weight i.next
    | Iop(Itailcall_ind) -> ()
    | Iop(Itailcall_imm _) -> ()
    | Iop _ ->
        prefer weight i.next
    | Iifthenelse(_tst, ifso, ifnot) ->
        prefer weight ifso;
        prefer weight ifnot;
        prefer weight i.next
    | Iswitch(_index, cases) ->
        for i = 0 to Array.length cases - 1 do
          prefer weight cases.(i)
        done;
        prefer weight i.next
    | Icatch(rec_flag, handlers, body) ->
        prefer weight body;
        let weight_h =
          match rec_flag with
          | Cmm.Recursive ->
              (* Avoid overflow of weight and spill_cost *)
              if weight < 1000 then 8 * weight else weight
          | Cmm.Nonrecursive ->
              weight in
        List.iter (fun (_nfail, handler) -> prefer weight_h handler) handlers;
        prefer weight i.next
    | Iexit _ ->
        ()
    | Itrywith(body, handler) ->
        prefer weight body; prefer weight handler; prefer weight i.next
    | Iraise _ -> ()
  in

  interf fundecl.fun_body; prefer 8 fundecl.fun_body
