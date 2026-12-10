(* TEST *)

(* Each lazy value is forced three times. The computations return an
   exception, raise it, or raise from an infix closure. *)

let rec f () = if Sys.opaque_identity false then g () else 0
and g () = if f () = 0 then raise Exit else 1

let force show l =
  match Lazy.force l with
  | v -> "returned " ^ show v
  | exception e -> "raised " ^ Printexc.to_string e

let () =
  List.iter (fun e ->
      let returns = Lazy.from_fun (fun () -> e) in
      let raises = Lazy.from_fun (fun () -> raise e) in
      for _ = 1 to 3 do
        print_endline (force Printexc.to_string returns);
        print_endline (force Printexc.to_string raises)
      done)
    [Not_found; Failure "x"];
  let infix = Lazy.from_fun g in
  for _ = 1 to 3 do print_endline (force string_of_int infix) done
