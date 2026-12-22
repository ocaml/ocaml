(* TEST
 include unix;
 hasunix;
 not target-windows;
 { bytecode; }{ native; }
*)

(* A missing entry raises Not_found, including on hosts where an NSS
   service listed for it is not available (#15378). *)
let () =
  match Unix.getgrnam "ocaml-test-no-such-group" with
  | exception Not_found -> ()
  | _ -> assert false

let () =
  match Unix.getpwnam "ocaml-test-no-such-user" with
  | exception Not_found -> ()
  | _ -> assert false

(* If the current gid has an entry, look it up by name too. *)
let () =
  match Unix.getgrgid (Unix.getgid ()) with
  | exception Not_found -> ()
  | g -> assert ((Unix.getgrnam g.Unix.gr_name).Unix.gr_gid = g.Unix.gr_gid)
