(* TEST *)

(* [mid] declines [E1] after a minor GC has promoted the continuation of
   [inner]. The reperform links the stacks of [mid] and [outer] onto that
   continuation, and the young [s] in [outer]'s frame must survive the
   minor GC that runs before the continuation is resumed. *)

type _ Effect.t += E1 : unit Effect.t | E2 : unit Effect.t

let inner () = Effect.perform E1; 1

let mid () =
  match inner () with
  | v -> v
  | effect E1, _ when (Gc.minor (); Effect.perform E2; false) -> assert false

let outer () =
  match mid () with
  | v -> v
  | effect E2, k ->
      let s = Bytes.make 7 'x' in
      let v = Effect.Deep.continue k () in
      v + Bytes.length s

let stash : (unit, int) Effect.Deep.continuation option ref = ref None

let () =
  ignore (match outer () with
          | v -> v
          | effect E1, k -> stash := Some k; 0);
  Gc.minor ();
  for _ = 1 to 100 do ignore (Sys.opaque_identity (Bytes.make 64 'y')) done;
  match !stash with
  | Some k -> Printf.printf "%d\n" (Effect.Deep.continue k ())
  | None -> ()
