(* TEST *)

(* A long chain of suspended continuations, each holding the next one in
   its fiber stack. Promoting and marking the chain must not use C stack
   in proportion to its length. *)

open Effect
open Effect.Deep

type _ Effect.t += Suspend : unit Effect.t

(* Unboxed, so that the fiber stack holds the continuation itself. *)
type k = K of (unit, k) continuation [@@unboxed]

let links = 300_000

(* Building a link allocates fewer than 20 words, so the whole chain is
   still young when [Gc.full_major] promotes it in one minor GC. *)
let () = Gc.set { (Gc.get ()) with minor_heap_size = 20 * links }

let handler =
  { retc = Fun.id;
    exnc = raise;
    effc = fun (type a) (e : a Effect.t) ->
      match e with
      | Suspend -> Some (fun (k : (a, k) continuation) -> K k)
      | _ -> None }

let rec build n =
  match_with (fun () ->
    if n = 0 then (perform Suspend; raise Exit)
    else begin
      let inner = build (n - 1) in
      perform Suspend;
      Sys.opaque_identity inner
    end) () handler

let rec length n (K k) =
  match continue k () with
  | inner -> length (n + 1) inner
  | exception Exit -> n

let chain = ref (build links)

let () =
  Gc.full_major ();
  print_int (length 0 !chain);
  print_newline ()
