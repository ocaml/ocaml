(* Child program that does allocation work.
   Three variants:
    - <exe> once
      in a loop, 100 times, allocate 1000 small blocks and one big block,
      and do a minor, after the loop do a full major, and perform a final
      direct allocation to catch missed allocation at termination
    - <exe> seq <N>
      do the same in spawned domains, in sequence, N times,
      do the full major once at the end
    - <exe> par <N>
      do the same in spawned domains, in parallel, N times,
      do the full major in one of the domains
   Used by test_gc_stats_match.ml.

   With OCAMLRUNPARAM=v=0x400, the runtime prints GC stats to stderr at exit.
   With OCAML_RUNTIME_EVENTS_START=1, runtime events are enabled from startup.
   The parent compares the v=0x400 stats with runtime event counters. *)

let alloc_loop full_major () =
  (* Do allocation that triggers multiple minor GCs *)
  let r = ref [] in
  for _ = 1 to 100 do
    for i = 1 to 1000 do
      r := (Sys.opaque_identity ([|i|])) :: !r
    done;
    r := Array.make 4096 (List.hd !r).(0) :: !r;
    Gc.minor ()
  done;

  (* Do a major GC *)
  if full_major then Gc.full_major ();

  (* Increase probability of a remaining direct alloc *)
  r := Array.make 4096 (List.hd !r).(0) :: !r;

  (* Keep data alive until exit *)
  let _ = Sys.opaque_identity !r in
  ()

let () =
  match Sys.argv with
  | [| _ ; "seq" ; n|] ->
    let n = int_of_string n in
    Seq.init n (fun i -> Domain.spawn (alloc_loop (i = n - 1)))
    |> Seq.fold_left (fun () di -> Domain.join di) ()
  | [| _ ; "par" ; n|] ->
    let n = int_of_string n in
    List.init n (fun i -> Domain.spawn (alloc_loop (i = n - 1)))
    |> List.iter Domain.join
  | [| _ ; "once" |] -> alloc_loop true ()
  | _ -> failwith "Usage: gc_stats_child (seq <N>|par <N>|once)"
