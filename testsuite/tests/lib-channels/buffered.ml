(* TEST *)

(* baseline *)
let () =
  print_string "stdout 1\n";
  prerr_string "stderr 1\n";
  flush stdout;
  flush stderr

(* stderr unbuffered *)
let () =
  Out_channel.set_buffered stderr false;
  print_string "stdout 2\n";
  prerr_string "stderr 2\n";
  print_string (Bool.to_string (Out_channel.is_buffered stderr));
  print_char '\n';
  flush stdout

(* switching to unbuffered flushes the channel *)
let () =
  print_string "stdout 3\n";
  prerr_string "stderr 3\n";
  Out_channel.set_buffered stderr false;
  flush stdout

(* stderr back to buffered *)
let () =
  Out_channel.set_buffered stderr true;
  print_string "stdout 4\n";
  prerr_string "stderr 4\n";
  print_string (Bool.to_string (Out_channel.is_buffered stderr));
  print_char '\n';
  flush stdout;
  flush stderr

(* output_bigarray respects buffering *)
let () =
  let filename = "buffered_bigarray.tmp" in
  let ba =
    Bigarray.Array1.init Bigarray.int8_unsigned Bigarray.c_layout 4
      (fun i -> i + 65)
  in
  let file_size () =
    In_channel.with_open_bin filename In_channel.length |> Int64.to_string
  in
  let oc = Out_channel.open_bin filename in
  Out_channel.set_buffered oc false;
  Out_channel.output_bigarray oc ba 0 4;
  print_endline (file_size ());
  Out_channel.close oc;
  let oc = Out_channel.open_bin filename in
  Out_channel.set_buffered oc false;
  Out_channel.output_bigarray oc ba 1 2;
  print_endline (file_size ());
  Out_channel.close oc;
  let oc = Out_channel.open_bin filename in
  Out_channel.output_bigarray oc ba 0 4;
  print_endline (file_size ());
  Out_channel.flush oc;
  print_endline (file_size ());
  Out_channel.close oc;
  Sys.remove filename
