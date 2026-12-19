(* TEST
 multicore;
 not tsan; (* TSan detects the intentional data race *)
 {
   bytecode;
 }
 {
   native;
 }
*)

(* A record filled into a shared array by [Array.fill] must be read by
   another domain with its initialising writes. *)

type r = { a : int; b : int; c : int; d : int }

let n = 64
let arr = Array.make n { a = 0; b = 0; c = 0; d = 0 }
let started = Atomic.make false
let done_ = Atomic.make false

let () =
  let reader = Domain.spawn (fun () ->
    let bad = ref 0 and i = ref 0 in
    Atomic.set started true;
    while not (Atomic.get done_) do
      let v = arr.(!i land (n - 1)) in
      if not (v.a = v.b && v.b = v.c && v.c = v.d) then incr bad;
      incr i
    done;
    !bad)
  in
  while not (Atomic.get started) do Domain.cpu_relax () done;
  for i = 1 to 500_000 do
    Array.fill arr 0 n { a = i; b = i; c = i; d = i }
  done;
  Atomic.set done_ true;
  Printf.printf "inconsistent reads: %d\n" (Domain.join reader)
