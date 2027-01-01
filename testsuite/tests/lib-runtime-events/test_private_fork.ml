(* TEST
 include runtime_events;
 include unix;
 unset OCAML_RUNTIME_EVENTS_START;
 hasunix;
 not target-windows;
 {
   bytecode;
 }{
   native;
 }
*)

(* Tests in-memory event ringbuffer with forks *)

let saw_full_major cursor =
  let seen = ref false in
  let runtime_end _ _ phase =
    if phase = Runtime_events.EV_EXPLICIT_GC_FULL_MAJOR then seen := true
  in
  let callbacks = Runtime_events.Callbacks.create ~runtime_end () in
  ignore (Runtime_events.read_poll cursor callbacks None);
  !seen

let () =
  Runtime_events.start ();
  let cursor = Runtime_events.create_cursor None in
  match Unix.fork () with
  | 0 ->
    ignore (saw_full_major cursor);
    Runtime_events.free_cursor cursor;
    let cursor = Runtime_events.create_cursor None in
    Gc.full_major ();
    assert (saw_full_major cursor);
    Runtime_events.free_cursor cursor
  | child_pid ->
    Gc.full_major ();
    assert (saw_full_major cursor);
    Runtime_events.free_cursor cursor;
    match Unix.waitpid [] child_pid with
    | _, Unix.WEXITED 0 -> ()
    | _ -> assert false
