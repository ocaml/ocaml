(* TEST
 include unix;
 hasunix;
 linux;
 {
   bytecode;
 }{
   native;
 }
*)

let rss_kb () =
  let ic = open_in "/proc/self/status" in
  let rec find_rss () =
    let line = input_line ic in
    if String.length line >= 6 && String.sub line 0 6 = "VmRSS:" then
      Scanf.sscanf line "VmRSS: %d kB" (fun rss -> rss)
    else
      find_rss ()
  in
  let rss = find_rss () in
  close_in ic;
  rss

let iterations = 8
let value = String.make (8 lsl 20) 'x'

let write_failed () =
  let read_end, write_end = Unix.pipe () in
  Unix.close read_end;
  let oc = Unix.out_channel_of_descr write_end in
  let failed =
    try
      Marshal.to_channel oc value [];
      false
    with Sys_error _ ->
      true
  in
  (try close_out oc with Sys_error _ -> ());
  failed

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let before = rss_kb () in
  let failures = ref 0 in
  for _ = 1 to iterations do
    if write_failed () then incr failures
  done;
  Gc.compact ();
  let after = rss_kb () in
  if !failures <> iterations then
    print_endline "write did not fail"
  else if after - before > 32 * 1024 then
    print_endline "memory grew"
  else
    print_endline "ok"
