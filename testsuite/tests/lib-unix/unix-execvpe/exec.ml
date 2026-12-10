(* TEST
 unset FOO;
 include unix;
 script = "sh ${test_source_directory}/has-execvpe.sh";
 hasunix;
 script;
 {
   bytecode;
 }{
   native;
 }
*)

open Printf

let _ =
  let arg = Array.sub Sys.argv 1 (Array.length Sys.argv - 1) in
  let prog, arg =
    if arg.(0) = "-empty-argv" then arg.(1), [||] else arg.(0), arg in
  let env = Array.append [|"FOO=foo"|] (Unix.environment()) in
  try
    Unix.execvpe prog arg env
  with
  | Unix.Unix_error(Unix.ENOENT, _, arg) ->
      eprintf "No such file %s\n" arg; exit 2
  | Unix.Unix_error(Unix.EACCES, _, arg) ->
      eprintf "Permission denied %s\n" arg; exit 2
  | Unix.Unix_error(err, fn, arg) ->
      eprintf "Other error %s - %s - %s\n" (Unix.error_message err) fn arg;
      exit 4
