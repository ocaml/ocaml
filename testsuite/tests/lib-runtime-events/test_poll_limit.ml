(* TEST
 include runtime_events;
 {
   bytecode;
 }{
   native;
 }
*)

type Runtime_events.User.tag += T

let ev = Runtime_events.(User.register "u" T Type.unit)

let () =
  Runtime_events.start ();
  (* create some events *)
  Gc.full_major ();
  let cursor = Runtime_events.create_cursor None in
  let callbacks = Runtime_events.Callbacks.create () in
  for n = 1 to 100 do
    let processed = Runtime_events.read_poll cursor callbacks (Some n) in
    assert (processed <= n)
  done;
  try
    let _ : int = Runtime_events.read_poll cursor callbacks (Some ~-1) in
    assert false
  with Invalid_argument _ ->
    (* create some more events *)
    Gc.full_major ();
    let n : int = Runtime_events.read_poll cursor callbacks (Some 0) in
    assert (n = 0);
    let n : int = Runtime_events.read_poll cursor callbacks None in
    assert (n > 0);
    (* [Some 0] reads nothing, and leaves pending events for the next poll *)
    let seen = ref 0 in
    let counting =
      Runtime_events.Callbacks.(create ()
        |> add_user_event Runtime_events.Type.unit
             (fun _ _ e () -> if e == ev then incr seen))
    in
    for _ = 1 to 3 do Runtime_events.User.write ev () done;
    let n : int = Runtime_events.read_poll cursor counting (Some 0) in
    assert (n = 0 && !seen = 0);
    let _ : int = Runtime_events.read_poll cursor counting None in
    assert (!seen = 3);

    (* when there are no more events, this is a no-op *)
    let n : int = Runtime_events.read_poll cursor counting (Some 0) in
    assert (n = 0 && !seen = 3);
    (* seen stays the same *)
    let _ : int = Runtime_events.read_poll cursor counting None in
    assert (!seen = 3);

    (* user events count against the limit *)
    Runtime_events.User.write ev ();
    Runtime_events.User.write ev ();
    let n : int = Runtime_events.read_poll cursor callbacks (Some 1) in
    assert (n = 1)
