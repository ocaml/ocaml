(* TEST *)

(* The same as reperform_promoted_deep.ml with shallow handlers: the effect
   function of [p] declines [E1] after a minor GC has promoted the
   continuation of its fiber, and the young [s] in [m]'s frame must survive
   the minor GC that runs before the continuation is resumed. *)

open Effect
open Effect.Shallow

type _ Effect.t += E1 : unit Effect.t | E2 : unit Effect.t

let plain : (int, int) handler =
  { retc = (fun x -> x); exnc = raise; effc = (fun _ -> None) }

let p () =
  continue_with (fiber (fun () -> perform E1; 1)) ()
    { plain with effc = (fun (type a) (e : a Effect.t) ->
        match e with
        | E1 -> Gc.minor (); perform E2; None
        | _ -> None) }

let m () =
  continue_with (fiber p) ()
    { plain with effc = (fun (type a) (e : a Effect.t) ->
        match e with
        | E2 -> Some (fun (k : (a, int) continuation) ->
            let s = Bytes.make 7 'x' in
            let v = continue_with k () plain in
            v + Bytes.length s)
        | _ -> None) }

let stash : (unit, int) continuation option ref = ref None

let () =
  let r0 =
    continue_with (fiber m) ()
      { plain with effc = (fun (type a) (e : a Effect.t) ->
          match e with
          | E1 -> Some (fun (k : (a, int) continuation) -> stash := Some k; 0)
          | _ -> None) } in
  Printf.printf "%d\n" r0;
  Gc.minor ();
  for _ = 1 to 100 do ignore (Sys.opaque_identity (Bytes.make 64 'y')) done;
  match !stash with
  | Some k -> Printf.printf "%d\n" (continue_with k () plain)
  | None -> ()
