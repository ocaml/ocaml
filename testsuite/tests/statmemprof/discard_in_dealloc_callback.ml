(* TEST *)

(* Stop and discard the profile in a callback, which returns or raises,
   with or without a GC in the callback: the callback entry must not be
   used after the table of the discarded profile is cleared. *)

module MP = Gc.Memprof

exception E

let keep = ref []
let last = ref (ref 0)

let run raise_exn =
  let profile = ref None in
  let fired = ref false in
  let dealloc_major () =
    if not !fired then begin
      fired := true;
      MP.stop ();
      MP.discard (Option.get !profile);
      if raise_exn then raise E
    end in
  let tracker = { MP.null_tracker with
                  alloc_minor = (fun _ -> Some ());
                  promote = (fun () -> Some ());
                  dealloc_major } in
  profile := Some (MP.start ~sampling_rate:1.0 ~callstack_size:1 tracker);
  keep := [];
  for i = 1 to 10_000 do keep := ref i :: !keep done;
  last := ref 0;
  Gc.full_major ();
  last := ref 1;
  let caught = ref false in
  (try Gc.full_major (); Gc.full_major () with E -> caught := true);
  ignore (Sys.opaque_identity !keep);
  assert !fired;
  assert (!caught = raise_exn)

let run_with_gc () =
  let profile = ref None in
  let fired = ref false in
  let alloc_minor _ =
    (match !profile with
     | Some p when not !fired ->
         fired := true;
         MP.stop ();
         MP.discard p;
         Gc.minor ()
     | _ -> ());
    Some () in
  let tracker = { MP.null_tracker with alloc_minor } in
  profile := Some (MP.start ~sampling_rate:1.0 ~callstack_size:1 tracker);
  keep := [];
  for i = 1 to 100 do keep := ref i :: !keep done;
  ignore (Sys.opaque_identity !keep);
  assert !fired

let () = run false; run true; run_with_gc ()
