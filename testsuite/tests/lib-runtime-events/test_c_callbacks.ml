(* TEST
 modules = "stubs.c";
 include runtime_events;
*)

(* Check that C consumers can set every kind of callback on a cursor *)

open Runtime_events

external check_all_callbacks : unit -> unit = "check_all_callbacks"

type User.tag += Test

let string_type =
  let encode buf s =
    Bytes.blit_string s 0 buf 0 (String.length s);
    String.length s
  in
  Type.register ~encode ~decode:(fun buf len -> Bytes.sub_string buf 0 len)

let unit_event = User.register "test.unit" Test Type.unit
let span_event = User.register "test.span" Test Type.span
let int_event = User.register "test.int" Test Type.int
let custom_event = User.register "test.custom" Test string_type

let () =
  start ();
  User.write unit_event ();
  User.write span_event Type.Begin;
  User.write span_event Type.End;
  User.write int_event 17;
  User.write custom_event "hello";
  Gc.minor ();
  check_all_callbacks ()
