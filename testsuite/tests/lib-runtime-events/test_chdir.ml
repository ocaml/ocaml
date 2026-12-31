(* TEST
 include runtime_events;
 include unix;
 hasunix;
 not target-windows;
 {
   bytecode;
 }{
   native;
 }
*)

let run_child chdir =
  (* flush before forking, otherwise we get duplicate output *)
  flush_all ();
  let child_pid = Unix.fork () in
  if child_pid == 0 then begin
    Runtime_events.start ();
    let path = Printf.sprintf "%s/%d.events" (Unix.getcwd ()) (Unix.getpid ()) in
    if chdir then
      Unix.chdir (Filename.get_temp_dir_name ());
    assert (Sys.file_exists path);
    exit 0
  end
  else begin
    (* wait for child *)
    Unix.wait () |> ignore;
    (* check ring file presence *)
    let path = Printf.sprintf "%d.events" child_pid in
    let exists = Sys.file_exists path in
    Printf.printf "chdir: %b, file exists after child exits: %b\n" chdir exists;
    (* flush before forking, otherwise we get duplicate output *)
    flush_all ();

    (* now start events in the parent, and check where the child creates the file *)
    let cwd = Unix.getcwd () in
    Runtime_events.start ();
    if chdir then
      Unix.chdir (Filename.get_temp_dir_name ());
    let child_pid = Unix.fork () in
    if child_pid == 0 then begin
      let path = Printf.sprintf "%s/%d.events" cwd (Unix.getpid ()) in
      assert (Sys.file_exists path);
      exit 0
    end else begin
      (* wait for child *)
      Unix.wait () |> ignore;
      (* check ring file presence *)
      let path = Printf.sprintf "%s/%d.events" cwd child_pid in
      let exists = Sys.file_exists path in
      Printf.printf "chdir parent: %b, file exists after child exits: %b\n" chdir exists
    end
  end

let () =
  [ false; true ] |> List.iter @@ fun chdir ->
  run_child chdir
