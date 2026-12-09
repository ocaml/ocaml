(* TEST
   arch64;
*)

(* Bug report from #15444: constant match turned into array load *)
let () =
  let result =
    match Sys.opaque_identity (1 lsl 60) with
    | 0x1000000000000000 -> 1
    | 0x1000000000000001 -> 2
    | 0x1000000000000002 -> 0
    | _ -> 0
  in
  assert (result = 1)

(* Equivalent bug with Array.unsafe_get *)
let[@inline never] get (a : int array) i = Array.unsafe_get a (i - (1 lsl 60))

let () =
  let a = [|42|] in
  assert (get a (1 lsl 60) = 42)
