(* TEST *)

(* A Forward_tag block, which the minor GC may short-circuit instead of
   promoting, must not be cleared as an ephemeron key while it is still
   alive (#15311). *)

(* A forced lazy value. *)
let () =
  let l : int ref Lazy.t = lazy (ref (Sys.opaque_identity 42)) in
  let e = Ephemeron.K1.make l 42 in
  ignore (Lazy.force (Sys.opaque_identity l));
  Gc.minor ();
  Printf.printf "data %b\n" (Option.is_some (Ephemeron.K1.query e l));
  Printf.printf "alive %d\n" !(Lazy.force (Sys.opaque_identity l))

(* An eager [lazy x] of unknown type, which is compiled to a Forward_tag
   block and never forced. *)
let mk (x : 'a) = lazy x

let () =
  let l = mk (ref (Sys.opaque_identity 44)) in
  let e = Ephemeron.K1.make l 44 in
  Gc.minor ();
  Printf.printf "data %b\n" (Option.is_some (Ephemeron.K1.query e l));
  Printf.printf "alive %d\n" !(Lazy.force (Sys.opaque_identity l))

(* A forced lazy value in a weak array. *)
let () =
  let l : int ref Lazy.t = lazy (ref (Sys.opaque_identity 45)) in
  let w = Weak.create 1 in
  Weak.set w 0 (Some l);
  ignore (Lazy.force (Sys.opaque_identity l));
  Gc.minor ();
  Printf.printf "weak %b\n"
    (match Weak.get w 0 with Some l' -> l' == l | None -> false);
  Printf.printf "alive %d\n" !(Lazy.force (Sys.opaque_identity l))

(* A forced lazy value with another domain running, so the minor GC is
   parallel. *)
let () =
  let stop = Atomic.make false in
  let d = Domain.spawn (fun () ->
    while not (Atomic.get stop) do
      ignore (Sys.opaque_identity (ref 0)); Domain.cpu_relax ()
    done) in
  let l : int ref Lazy.t = lazy (ref (Sys.opaque_identity 43)) in
  let e = Ephemeron.K1.make l 43 in
  ignore (Lazy.force (Sys.opaque_identity l));
  Gc.minor ();
  Printf.printf "data %b\n" (Option.is_some (Ephemeron.K1.query e l));
  Printf.printf "alive %d\n" !(Lazy.force (Sys.opaque_identity l));
  Atomic.set stop true;
  Domain.join d
