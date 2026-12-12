(* TEST *)

(* [mid] declines [E1] on a different domain from the one that allocated
   the continuation of [inner]. That continuation may still be in the
   minor heap of the first domain. *)

type _ Effect.t += E1 : unit Effect.t | E2 : unit Effect.t

let inner () = Effect.perform E1; 1

let mid () =
  match inner () with
  | v -> v
  | effect E1, _ when (Effect.perform E2; false) -> assert false

let () =
  let r =
    match mid () with
    | v -> v
    | effect E2, k ->
        Domain.join (Domain.spawn (fun () ->
          match Effect.Deep.continue k () with
          | v -> v + 10
          | effect E1, k1 -> Effect.Deep.continue k1 ()))
  in
  Printf.printf "%d\n" r
