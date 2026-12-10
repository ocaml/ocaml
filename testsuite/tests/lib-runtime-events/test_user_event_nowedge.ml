(* TEST
 include runtime_events;
 include unix;
 hasunix;
 set OCAML_RUNTIME_EVENTS_PRESERVE = "1";
 not target-windows;
 {
   bytecode;
 }{
   native;
 }
*)
open Runtime_events

type User.tag += Ev of int

let () =
  let parent_cwd = Sys.getcwd () in
  let child_pid = Unix.fork () in
  (* child generates events*)
  if child_pid == 0 then
  begin
    start ();
    let first = User.register "1" (Ev 1) Type.int in
    User.write first 1;
    for i = 2 to 8192 do
      let ev = User.register (string_of_int i) (Ev i) Type.int in
      User.write ev i;
      (* The consumer cannot register the last name. Write that event
         twice, so that the consumer skips it once by failing to register
         it and once from its cache. *)
      if i = 8192 then User.write ev i
    done;
    (* an event after the one that the consumer cannot register *)
    User.write first 0
  end
  else
  (* parent consumes events *)
  begin
  Unix.waitpid [] child_pid |> ignore;
  let _ = User.register "test" (Ev 0) Type.int in
  let cursor = create_cursor (Some (parent_cwd, child_pid)) in
  let count = ref 0 and last = ref (-1) in
  let callback_counter _ _ ev v =
    incr count;
    last := v
  in
  let callbacks =
    Callbacks.create ()
    |> Callbacks.add_user_event Type.int callback_counter
  in
  let finally () = Runtime_events.free_cursor cursor in
  Fun.protect ~finally @@ fun () ->
  (* "test" took a slot, so the consumer cannot register the last of the
     child's 8192 names. It skips that event and reads the one after it. *)
  let (_ : int) = read_poll cursor callbacks None in
  assert (!count = 8192);
  assert (!last = 0)
  end
