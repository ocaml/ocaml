(* TEST *)

(* [sub_left] and [sub_right] have no dimension to reduce on a
   zero-dimensional bigarray. *)

open Bigarray

let test name f =
  match f () with
  | _ -> Printf.printf "%s: accepted\n" name
  | exception Invalid_argument msg -> Printf.printf "%s: %s\n" name msg

let () =
  let c = Genarray.create float64 c_layout [||] in
  let f = Genarray.create float64 fortran_layout [||] in
  test "sub_left" (fun () -> Genarray.sub_left c 0 0);
  test "sub_right" (fun () -> Genarray.sub_right f 1 0)
