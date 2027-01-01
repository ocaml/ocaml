(* TEST
 include unix;
 include runtime_events;
 set OCAML_RUNTIME_EVENTS_START = "1";
 hasunix;
 not-root;
 {
   bytecode;
 }{
   native;
 }
*)

(* Tests that [create_cursor]:
 * - does manage to attach to this process if we provide the right PID
 * - does not depend on the .events file to attach to [None]
 *)

let create_and_free ?(pid) () =
  try
    let dir_and_pid = Option.map (fun p -> ".", p) pid in
    let cur = Runtime_events.create_cursor dir_and_pid in
    Runtime_events.free_cursor cur;
    print_endline "OK"
  with Failure msg -> print_endline msg

(* Windows workaround to get the correct PID *)
let find_events_pid cursor =
  Scanf.sscanf (Option.get (Runtime_events.path())) "%d.events" Fun.id

(* force failure of [create_cursor] on the .events file *)
let make_unreadable () =
  (* NOTE: Only works if the current user isn't root *)
  Unix.chmod (Option.get (Runtime_events.path())) 0o000

let () =
  Runtime_events.pause ();
  let pid = find_events_pid () in
  create_and_free ~pid (); (* success *)
  create_and_free (); (* success *)
  make_unreadable ();
  create_and_free ~pid (); (* fail, cannot open *)
  create_and_free (); (* success, the file is not needed *)
