(* TEST *)

(* The effect function of [mid] declines [E1] after a minor GC has
   promoted the continuation of [inner]. The reperform links the stacks of
   [mid] and [m_body] onto that continuation, and the young [s] in
   [m_body]'s frame must survive the minor GC that runs before the
   continuation is resumed. *)

open Effect
open Effect.Deep

type _ Effect.t += E1 : unit Effect.t | E2 : unit Effect.t

let inner () = perform E1; 1

let mid () =
  match_with inner ()
    { retc = (fun x -> x); exnc = raise;
      effc = (fun (type a) (e : a Effect.t) ->
        match e with
        | E1 -> Gc.minor (); perform E2; None
        | _ -> None) }

let m_body () =
  match_with mid ()
    { retc = (fun x -> x); exnc = raise;
      effc = (fun (type a) (e : a Effect.t) ->
        match e with
        | E2 -> Some (fun (k : (a, int) continuation) ->
            let s = Bytes.make 7 'x' in
            let v = continue k () in
            v + Bytes.length s)
        | _ -> None) }

let stash : (unit, int) continuation option ref = ref None

let () =
  let r0 =
    match_with m_body ()
      { retc = (fun x -> x); exnc = raise;
        effc = (fun (type a) (e : a Effect.t) ->
          match e with
          | E1 -> Some (fun (k : (a, int) continuation) -> stash := Some k; 0)
          | _ -> None) } in
  Printf.printf "%d\n" r0;
  Gc.minor ();
  for _ = 1 to 100 do ignore (Sys.opaque_identity (Bytes.make 64 'y')) done;
  match !stash with
  | Some k -> Printf.printf "%d\n" (continue k ())
  | None -> ()
