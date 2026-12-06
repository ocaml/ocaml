(* TEST *)

(* unbuffered output_bigarray should reach the file immediately *)

let () =
  let filename = "unbuffered_bigarray.tmp" in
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
