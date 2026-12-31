(* TEST *)

(* The sign of an exact zero in expressions that a back end may compile to a
   fused multiply-add, multiply-subtract or one of their negated forms.

   Every product below is exact, so the fused and the unfused evaluations
   compute the same value, down to the sign of a zero.  The reference hides
   the product behind [Sys.opaque_identity], which prevents fusion. *)

let[@inline never] neg_mul_sub a b c = -. (a *. b -. c)
let[@inline never] neg_mul_add a b c = -. (a *. b +. c)
let[@inline never] sub_mul a b c = c -. a *. b
let[@inline never] negmul_add a b c = -. (a *. b) +. c
let[@inline never] add_negmul a b c = c +. -. (a *. b)
let[@inline never] negmul_sub a b c = -. (a *. b) -. c
let[@inline never] mul_add a b c = a *. b +. c
let[@inline never] mul_sub a b c = a *. b -. c

let mul a b = Sys.opaque_identity (a *. b)

let tests = [
  "-. (a *. b -. c)", neg_mul_sub, (fun a b c -> -. (mul a b -. c));
  "-. (a *. b +. c)", neg_mul_add, (fun a b c -> -. (mul a b +. c));
  "c -. a *. b", sub_mul, (fun a b c -> c -. mul a b);
  "-. (a *. b) +. c", negmul_add, (fun a b c -> -. (mul a b) +. c);
  "c +. -. (a *. b)", add_negmul, (fun a b c -> c +. -. (mul a b));
  "-. (a *. b) -. c", negmul_sub, (fun a b c -> -. (mul a b) -. c);
  "a *. b +. c", mul_add, (fun a b c -> mul a b +. c);
  "a *. b -. c", mul_sub, (fun a b c -> mul a b -. c);
]

let values = [ 0.; -0.; 1.; -1.; 2.; -2.; infinity; neg_infinity ]

(* NaNs are equal whatever their sign and payload. *)
let same x y =
  (x <> x && y <> y) || Int64.bits_of_float x = Int64.bits_of_float y

let () =
  let failures = ref 0 in
  List.iter (fun (name, f, reference) ->
      List.iter (fun a -> List.iter (fun b -> List.iter (fun c ->
          let r = f a b c and e = reference a b c in
          if not (same r e) then begin
            incr failures;
            Printf.printf "%s with a = %h, b = %h, c = %h: %h, expected %h\n"
              name a b c r e
          end) values) values) values)
    tests;
  if !failures = 0 then print_endline "OK"
