(* TEST
 expect;
*)

let rec v = lazy (
  match match match match match match match match match match
  match match match match match match match match match match
  match match match match match match match match match match
  0
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
  with 0 -> 1 | y -> y with 0 -> 1 | y -> y with 0 -> 1 | y -> y
);;
[%%expect{|
val v : int lazy_t = <lazy>
|}];;
