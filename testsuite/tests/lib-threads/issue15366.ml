(* TEST
 include systhreads;
 hassysthreads;
 {
   bytecode;
 }{
   native;
 }
*)

(* #15366: [Event.wrap_abort] must run the abort action of each branch
   that is not chosen, also with several domains. *)

let test_size =
  try int_of_string (Sys.getenv "OCAML_TEST_SIZE")
  with Not_found | Failure _ -> 0

let domains = if test_size >= 2 then 4 else 2

let branches = 8
let iterations = 100_000

let () =
  let work () =
    let aborts = ref 0 and wrong = ref 0 in
    let ev =
      Event.choose
        (List.init branches (fun _ ->
           Event.wrap_abort (Event.always ()) (fun () -> incr aborts))) in
    for _ = 1 to iterations do
      aborts := 0;
      ignore (Event.poll ev);
      if !aborts <> branches - 1 then incr wrong
    done;
    !wrong in
  let ds = List.init domains (fun _ -> Domain.spawn work) in
  let wrong = List.fold_left (fun acc d -> acc + Domain.join d) 0 ds in
  Printf.printf "parallel: %d wrong polls\n" wrong
