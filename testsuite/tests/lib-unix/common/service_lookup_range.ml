(* TEST
 include unix;
 hasunix;
 {
   bytecode;
 }{
   native;
 }
*)

let accepts f =
  match f () with
  | () | exception Not_found -> ()

let rejects f =
  match f () with
  | () -> assert false
  | exception Invalid_argument _ -> ()

let getservbyport port () =
  ignore (Unix.getservbyport port "tcp")

let getprotobynumber proto () =
  ignore (Unix.getprotobynumber proto)

let getnameinfo opts port () =
  let addr = Unix.ADDR_INET (Unix.inet_addr_loopback, port) in
  ignore (Unix.getnameinfo addr (Unix.NI_NUMERICHOST :: opts))

let check_port expected port =
  expected (getservbyport port);
  expected (getnameinfo [] port);
  expected (getnameinfo [Unix.NI_NUMERICSERV] port)

let () =
  List.iter (check_port accepts) [0; 80; 65535];
  List.iter (check_port rejects) [-1; 65536 + 80; max_int; min_int];
  accepts (getprotobynumber 6);
  (* On 32-bit platforms, every OCaml [int] fits in a C [int]. *)
  if Sys.int_size > 32 then
    List.iter (fun n -> rejects (getprotobynumber n))
      [(1 lsl 32) + 6; max_int; min_int]
