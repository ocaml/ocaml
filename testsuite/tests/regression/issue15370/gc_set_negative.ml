(* TEST *)

(* Gc.set used to convert [space_overhead], [custom_major_ratio] and
   [custom_minor_ratio] to an unsigned integer before clamping, so a
   negative value wrapped around to a huge number and the major GC
   stopped collecting altogether (#15370). Values below 1 must now be
   treated as 1, like 0 always was. *)

let check_valid so cmr cmr2 =
  let g0 = Gc.get () in
  Gc.set { g0 with
           Gc.space_overhead = so;
           custom_major_ratio = cmr;
           custom_minor_ratio = cmr2 };
  let g = Gc.get () in
  assert (g.Gc.space_overhead >= 1);
  assert (g.Gc.custom_major_ratio >= 1);
  assert (g.Gc.custom_minor_ratio >= 1);
  (* Allocation must still trigger major collection work. *)
  let before = (Gc.quick_stat ()).Gc.major_collections in
  let keep = ref [] in
  for _ = 1 to 100_000 do
    keep := Array.make 20 0 :: !keep
  done;
  keep := [];
  Gc.full_major ();
  let after = (Gc.quick_stat ()).Gc.major_collections in
  assert (after > before);
  Gc.set { g with
           Gc.space_overhead = g0.Gc.space_overhead;
           custom_major_ratio = g0.Gc.custom_major_ratio;
           custom_minor_ratio = g0.Gc.custom_minor_ratio }

let () = check_valid (-100) (-100) (-100);
         check_valid 0 0 0;
         check_valid 120 44 100
