(* TEST *)

(* On amd64, multiplications by 3, 5 and 9 are compiled to LEA.
   Check them against multiplications by a constant hidden from the
   compiler. *)

let[@inline never] mul x y = x * Sys.opaque_identity y

let[@inline never] m3 x = x * 3
let[@inline never] m5 x = 5 * x
let[@inline never] m9 x = x * 9

(* The constant is folded into the displacement *)
let[@inline never] m3_ofs x = (x + 7) * 3

(* Operand is a mutable variable *)
let[@inline never] m9_ref x =
  let r = ref x in
  for _ = 1 to 2 do r := !r * 9 done;
  !r

(* Operand is unboxed, and the product is not added to anything *)
let[@inline never] nat5 x =
  let y = Nativeint.of_int x in
  Nativeint.mul y 5n

(* Operand is loaded from a box *)
let[@inline never] i64_3 x = Int64.mul x 3L

let () =
  List.iter (fun x ->
      assert (m3 x = mul x 3);
      assert (m5 x = mul x 5);
      assert (m9 x = mul x 9);
      assert (m3_ofs x = mul (x + 7) 3);
      assert (m9_ref x = mul (mul x 9) 9);
      assert (nat5 x =
              Nativeint.mul (Nativeint.of_int x) (Sys.opaque_identity 5n));
      let x64 = Int64.of_int x in
      assert (i64_3 x64 = Int64.mul x64 (Sys.opaque_identity 3L)))
    [0; 1; -1; 2; -2; 42; -42;
     max_int; min_int; max_int / 3; min_int / 3; max_int / 9 + 1;
     min_int / 5 - 1]
