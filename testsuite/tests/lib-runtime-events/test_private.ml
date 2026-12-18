(* TEST
 include runtime_events;
 include unix;
 unset OCAML_RUNTIME_EVENTS_START;
 hasunix;
 {
   bytecode;
 }{
   native;
 }
*)

(* Tests that:
 * - [create_cursor] fails on [None] if runtime events haven't been started
 * - [path] returns [None] with an in-memory ringbuffer (no
 *   OCAML_RUNTIME_EVENTS_START)
 * - [create_cursor] cannot attach to an in-memory ringbuffer by its pid
 *)

let () =
  begin match Runtime_events.create_cursor None with
  | _ -> assert false
  | exception Failure _ -> ()
  end;
  Runtime_events.start ();
  assert (Runtime_events.path () = None);
  begin match
    Runtime_events.create_cursor (Some (Sys.getcwd (), Unix.getpid ()))
  with
  | _ -> assert false
  | exception Failure _ -> ()
  end
