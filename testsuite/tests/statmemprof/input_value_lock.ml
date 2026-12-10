(* TEST *)

(* A memprof callback that writes to a channel and raises during
   [Marshal.from_channel] must not leave the input channel locked. *)

let () =
  let file = Filename.temp_file "input_value_lock" ".dat" in
  let oc = open_out_bin file in
  Marshal.to_channel oc (Array.init 100_000 (fun i -> i)) [];
  close_out oc;
  let ic = open_in_bin file in
  let tracker =
    { Gc.Memprof.null_tracker with
      alloc_major = (fun _ -> print_endline "callback"; raise Exit) } in
  let _ : Gc.Memprof.t =
    Gc.Memprof.start ~sampling_rate:1. ~callstack_size:0 tracker in
  (match Marshal.from_channel ic with
   | (_ : int array) -> print_endline "no callback"
   | exception Exit -> print_endline "Exit raised by callback");
  Gc.Memprof.stop ();
  close_in ic;
  Sys.remove file;
  print_endline "channel closed"
