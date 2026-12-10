(* TEST
 modules = "register_reused_domain_cstubs.c";
 include systhreads;
 hassysthreads;
 not target-windows;
 {
   bytecode;
 }{
   native;
 }
*)

(* A C thread registers in a domain that reuses the slot of a terminated
   domain, possibly before the new domain has initialised its master lock.
   The id of the new domain is predicted from the runtime's id allocation. *)

external register_start : int -> unit = "register_start"
external register_done : unit -> bool = "register_done"
external register_stop : unit -> unit = "register_stop"

let rec wait_registered n =
  register_done () || (n > 0 && (Thread.delay 0.01; wait_registered (n - 1)))

let () =
  Domain.join (Domain.spawn ignore);
  register_start ((Domain.self () :> int) + 2);
  let d = Domain.spawn (fun () ->
    Thread.delay 0.01;
    let t = Unix.gettimeofday () in
    while Unix.gettimeofday () -. t < 0.5 do () done)
  in
  Domain.join d;
  let registered = wait_registered 100 in
  register_stop ();
  print_endline (if registered then "registered" else "not registered")
