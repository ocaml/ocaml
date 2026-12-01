(* TEST
 include runtime_events;
 {
   bytecode;
 }{
   native;
 }
*)

(* The event limit of [read_poll] applies to the whole poll, not to each
   domain's ring. *)

type Runtime_events.User.tag += T

let ev = Runtime_events.(User.register "u" T Type.unit)

let write_events () =
  for _ = 1 to 10 do Runtime_events.User.write ev () done

let () =
  Runtime_events.start ();
  let cursor = Runtime_events.create_cursor None in
  let callbacks = Runtime_events.Callbacks.create () in
  (* leave events in the rings of two domains *)
  Domain.join (Domain.spawn write_events);
  write_events ();
  for limit = 1 to 5 do
    let n = Runtime_events.read_poll cursor callbacks (Some limit) in
    assert (n = limit)
  done
