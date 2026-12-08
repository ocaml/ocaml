(* TEST
 ocamlrunparam += ",s=256k";
*)

(* Unmarshalling a value larger than [Max_young_wosize] allocates its blocks
   directly in the major heap. This must schedule major GC work even if the
   program does not allocate in the minor heap, otherwise the major heap
   grows without bound (#14419). The size of the minor heap is fixed, since
   no slice is requested before a fifth of it has been allocated directly in
   the major heap. *)

let () =
  (* About 4000 words: an array of 1000 pairs. *)
  let data = Marshal.to_string (Array.init 1000 (fun i -> (i, i))) [] in
  let before = (Gc.quick_stat ()).major_collections in
  (* This loop does not allocate in the minor heap. *)
  for _ = 1 to 2_000 do
    let a : (int * int) array = Marshal.from_string data 0 in
    ignore (Sys.opaque_identity a)
  done;
  let after = (Gc.quick_stat ()).major_collections in
  (* Without major GC work scheduled by unmarshalling, no cycle completes. *)
  if after - before >= 1
  then print_endline "ok"
  else print_endline "error: no major cycle completed"
