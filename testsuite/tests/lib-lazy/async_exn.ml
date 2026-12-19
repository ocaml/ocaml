(* TEST *)

(* A memprof callback raises at each allocation of a force from the k-th
   on, for each k until the force completes. A later force must then give
   the result of the computation or an exception. *)

exception Inj

let armed = ref false
let count = ref 0
let target = ref 0

let tracker =
  let cb _ =
    if !armed then begin
      incr count;
      if !count >= !target then raise Inj
    end;
    None
  in
  { Gc.Memprof.null_tracker with alloc_minor = cb; alloc_major = cb }

let compute raises () =
  ignore (Sys.opaque_identity (ref 0));
  if raises then raise Exit else 42

let sweep name make force =
  let rec loop k =
    let l = make () in
    count := 0; target := k;
    let p = Gc.Memprof.start ~sampling_rate:1. tracker in
    armed := true;
    let injected =
      match force l with
      | _ -> armed := false; false
      | exception Exit -> armed := false; false
      | exception Inj -> armed := false; true
    in
    Gc.Memprof.stop ();
    Gc.Memprof.discard p;
    let error =
      match force l with
      | 42 -> None
      | _ -> Some "a wrong value"
      | exception (Exit | Inj) -> None
      | exception e -> Some (Printexc.to_string e)
    in
    match error with
    | Some e -> Printf.printf "%s: k=%d: %s\n" name k e
    | None ->
      if not injected then Printf.printf "%s: ok\n" name
      else if k < 1000 then loop (k + 1)
      else Printf.printf "%s: did not complete\n" name
  in
  loop 1

let () =
  sweep "Lazy.force, result"
    (fun () -> Lazy.from_fun (compute false)) (fun l -> Lazy.force l);
  sweep "Lazy.force, exception"
    (fun () -> Lazy.from_fun (compute true)) (fun l -> Lazy.force l);
  sweep "Lazy.Mutexed.force, result"
    (fun () -> Lazy.Mutexed.from_fun (compute false)) Lazy.Mutexed.force;
  sweep "Lazy.Mutexed.force, exception"
    (fun () -> Lazy.Mutexed.from_fun (compute true)) Lazy.Mutexed.force
