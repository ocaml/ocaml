(* TEST
 include config;
 binary_modules = "bitvector";
 bytecode;
*)

let raises f =
  match f () with
  | exception Invalid_argument _ -> true
  | _ -> false

(* A deterministic sequence of pseudo-random numbers *)
let state = ref 42
let random bound =
  state := (!state * 69069 + 12345) land 0x3fffffff;
  (!state lsr 8) mod bound

(* Compare a bit vector with an array of booleans under random updates *)
let test_against_model capacity =
  let s = Bitvector.create capacity in
  let model = Array.make capacity false in
  assert (Bitvector.capacity s = capacity);
  for _ = 1 to 20 * capacity do
    let i = random capacity in
    begin match random 3 with
    | 0 -> Bitvector.add s i; model.(i) <- true
    | 1 -> Bitvector.remove s i; model.(i) <- false
    | _ -> ()
    end;
    assert (Bitvector.mem s i = model.(i))
  done;
  Array.iteri (fun i b -> assert (Bitvector.mem s i = b)) model;
  Bitvector.clear s;
  for i = 0 to capacity - 1 do
    assert (not (Bitvector.mem s i))
  done

(* Elements outside of [0 .. capacity - 1] are rejected *)
let test_bounds capacity =
  let s = Bitvector.create capacity in
  List.iter (fun i ->
    assert (raises (fun () -> Bitvector.mem s i));
    assert (raises (fun () -> Bitvector.add s i));
    assert (raises (fun () -> Bitvector.remove s i)))
    [-1; capacity; capacity + 1; min_int; max_int];
  if capacity > 0 then begin
    (* The last element is usable and does not disturb its neighbour *)
    Bitvector.add s (capacity - 1);
    assert (Bitvector.mem s (capacity - 1));
    if capacity > 1 then assert (not (Bitvector.mem s (capacity - 2)));
    Bitvector.remove s (capacity - 1);
    assert (not (Bitvector.mem s (capacity - 1)))
  end

let () =
  assert (raises (fun () -> Bitvector.create (-1)));
  (* Capacities around multiples of the number of bits per byte *)
  for capacity = 0 to 33 do
    test_bounds capacity;
    if capacity > 0 then test_against_model capacity
  done;
  test_against_model 1000;
  test_bounds 1000;
  print_endline "All tests succeeded."
