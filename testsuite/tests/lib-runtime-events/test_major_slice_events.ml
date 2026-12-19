(* TEST
 include runtime_events;
 native;
*)

(* Tests the runtime events emitted for major GC slices:
   - a major slice span contains at least one sweep/mark/ephemeron subspan
     (slices which find no work have no span), and the counters of the GC's
     state appear only in slice spans;
   - major slice spans are balanced (they can nest: a slice which tries to
     run a stop-the-world section may instead take part in another domain's
     section, after which it may run a slice);
   - opportunistic slices have no spans of their own; each spin phase of
     opportunistic slices is instead aggregated into a single
     EV_MAJOR_MARK_OPPORTUNISTIC span containing exactly one
     EV_C_MAJOR_SLICE_WORK_DONE counter, and nothing else from a slice;
   - the counters of allocation since the last slice are never zero;
   - the workload produces major slice spans, and opportunistic spans which
     report work.

   The workload runs a domain making large allocations with plenty of live
   data (steady major GC work) alongside a domain churning short-lived
   allocations (frequent minor collections, so barrier waits with
   opportunistic slices). It is repeated, up to a limit, until it has
   produced both kinds of span. *)

open Runtime_events

let max_domains = 256
let in_opp = Array.make max_domains false
let opp_work_counters = Array.make max_domains 0
(* The number of subspans so far in each of a domain's open slice spans,
   innermost first. *)
let slices = Array.make max_domains []
let lost = Array.make max_domains false
let slice_spans = ref 0
let opp_work = ref 0
let violations = ref []

(* Once a domain has lost events, its spans may be missing their begins or
   ends and the checks misfire, so its later violations are not recorded. *)
let violation dom fmt =
  Printf.ksprintf
    (fun s ->
       if not lost.(dom) then
         violations := Printf.sprintf "domain %d: %s" dom s :: !violations)
    fmt

let runtime_begin dom _ts phase =
  match phase with
  | EV_MAJOR_MARK_OPPORTUNISTIC ->
    if in_opp.(dom) then violation dom "nested opportunistic span";
    in_opp.(dom) <- true;
    opp_work_counters.(dom) <- 0
  | EV_MAJOR_SLICE ->
    if in_opp.(dom) then violation dom "slice span in opportunistic span";
    slices.(dom) <- 0 :: slices.(dom);
    incr slice_spans
  | EV_MAJOR_SWEEP | EV_MAJOR_MARK | EV_MAJOR_EPHE_MARK | EV_MAJOR_EPHE_SWEEP ->
    if in_opp.(dom) then violation dom "slice subspan in opportunistic span";
    begin match slices.(dom) with
    | [] -> violation dom "slice subspan outside slice span"
    | n :: outer -> slices.(dom) <- (n + 1) :: outer
    end
  | _ -> ()

let runtime_end dom _ts phase =
  match phase with
  | EV_MAJOR_MARK_OPPORTUNISTIC ->
    if not in_opp.(dom) then
      violation dom "unmatched opportunistic span end"
    else if opp_work_counters.(dom) <> 1 then
      violation dom "%d work counters in opportunistic span"
        opp_work_counters.(dom);
    in_opp.(dom) <- false
  | EV_MAJOR_SLICE ->
    begin match slices.(dom) with
    | [] -> violation dom "unmatched slice span end"
    | n :: outer ->
      if n = 0 then violation dom "slice span with no subspans";
      slices.(dom) <- outer
    end
  | _ -> ()

let runtime_counter dom _ts counter v =
  match counter with
  | EV_C_MAJOR_SLICE_WORK_DONE ->
    if in_opp.(dom) then begin
      opp_work_counters.(dom) <- opp_work_counters.(dom) + 1;
      opp_work := !opp_work + v
    end
  | EV_C_MAJOR_HEAP_WORDS | EV_C_MAJOR_WORK_COUNTER | EV_C_MAJOR_ALLOC_COUNTER
  | EV_C_MAJOR_SLICE_TARGET | EV_C_MAJOR_SLICE_BUDGET ->
    if in_opp.(dom) || slices.(dom) = [] then
      violation dom "slice state counter outside slice span"
  | EV_C_MAJOR_ALLOCATED_WORDS | EV_C_MAJOR_DIRECT_ALLOCATED_WORDS
  | EV_C_MAJOR_SUSPENDED_ALLOCATED_WORDS | EV_C_MAJOR_RESUMED_ALLOCATED_WORDS
  | EV_C_MAJOR_ALLOCATED_WORK | EV_C_MAJOR_DEPENDENT_WORK
  | EV_C_MAJOR_EXTRA_WORK ->
    if v = 0 then violation dom "zero allocation counter";
    if in_opp.(dom) then
      violation dom "allocation counter in opportunistic span"
  | _ -> ()

let lost_events dom _words = lost.(dom) <- true

let callbacks =
  Callbacks.create ~runtime_begin ~runtime_end ~runtime_counter ~lost_events ()

let n_live = 50_000
let major_iters = 200_000
let churn_iters = 1_000_000
let max_rounds = 10

let workload cursor =
  let churner = Domain.spawn (fun () ->
    for _ = 1 to churn_iters do
      ignore (Sys.opaque_identity (Array.make 100 0.0))
    done)
  in
  let live = Array.make n_live [||] in
  for i = 1 to major_iters do
    live.(i mod n_live) <- Array.make 64 i;
    if i mod 500 = 0 then ignore (read_poll cursor callbacks None)
  done;
  ignore (Sys.opaque_identity live);
  Domain.join churner;
  ignore (read_poll cursor callbacks None)

let () =
  start ();
  let cursor = create_cursor None in
  let rounds = ref 0 in
  while !rounds < max_rounds && (!slice_spans = 0 || !opp_work = 0) do
    incr rounds;
    workload cursor
  done;
  List.iter print_endline (List.sort_uniq compare !violations);
  if !slice_spans = 0 then print_endline "no major slice spans";
  if !opp_work = 0 then print_endline "no opportunistic work";
  print_endline "OK"
