(* TEST
 readonly_files = "main.c";
 native-compiler;
 shared-libraries;
 not windows;
 not macosx;
 not tsan;
 {
   (* Shared library linked by ocamlopt *)
   setup-ocamlopt.byte-build-env;
   flags = "-output-complete-obj -runtime-variant _pic";
   program = "liblazybind.${sharedobjext}";
   all_modules = "lazybind.ml";
   ocamlopt.byte;
   script = "${cc} ${cflags} -I${ocamlsrcdir}/runtime -o main.exe main.c \
     -L. -Wl,-rpath,${test_build_directory} -llazybind ${nativecc_libs}";
   script;
   program = "./main.exe";
   arguments = "regs stack args effect";
   run;
   check-program-output;
 }{
   (* Shared library linked by ocamlopt with lazy binding *)
   setup-ocamlopt.byte-build-env;
   flags = "-output-complete-obj -runtime-variant _pic -ccopt -Wl,-z,lazy";
   program = "liblazybind.${sharedobjext}";
   all_modules = "lazybind.ml";
   ocamlopt.byte;
   script = "${cc} ${cflags} -I${ocamlsrcdir}/runtime -o main.exe main.c \
     -L. -Wl,-rpath,${test_build_directory} -llazybind ${nativecc_libs}";
   script;
   program = "./main.exe";
   arguments = "regs stack args effect";
   run;
   check-program-output;
 }{
   (* Shared library linked by the C compiler from an object *)
   setup-ocamlopt.byte-build-env;
   flags = "-output-complete-obj -runtime-variant _pic";
   program = "lazybind_all.${objext}";
   all_modules = "lazybind.ml";
   ocamlopt.byte;
   script = "${cc} -shared -Wl,-z,lazy -o liblazybind.${sharedobjext} \
     lazybind_all.${objext} ${nativecc_libs}";
   script;
   script = "${cc} ${cflags} -I${ocamlsrcdir}/runtime -o main.exe main.c \
     -L. -Wl,-rpath,${test_build_directory} -llazybind ${nativecc_libs}";
   script;
   program = "./main.exe";
   arguments = "regs stack args effect";
   run;
   check-program-output;
 }{
   (* Program linked with the shared runtime *)
   setup-ocamlopt.byte-build-env;
   flags = "-output-obj";
   program = "lazybind_obj.${objext}";
   all_modules = "lazybind.ml";
   ocamlopt.byte;
   script = "${cc} ${cflags} -I${ocamlsrcdir}/runtime -o main.exe main.c \
     lazybind_obj.${objext} \
     ${ocamlsrcdir}/runtime/libasmrun_shared.${sharedobjext} \
     -Wl,-rpath,${ocamlsrcdir}/runtime -Wl,-z,lazy ${nativecc_libs}";
   script;
   program = "./main.exe";
   arguments = "regs stack args effect";
   run;
   check-program-output;
 }
*)

(* Each case makes calls that, compiled through a PLT, would run the resolver
   on an OCaml stack. [args] does so only with the program in the shared
   library: with the shared runtime, [many] is in main.exe and binds locally. *)

(* Many values live in registers across the first call to caml_call_gc *)
let[@inline never] regs n =
  let a0 = n * 3 + 0 in
  let a1 = n * 4 + 1 in
  let a2 = n * 5 + 2 in
  let a3 = n * 6 + 3 in
  let a4 = n * 7 + 4 in
  let a5 = n * 8 + 5 in
  let a6 = n * 9 + 6 in
  let a7 = n * 10 + 7 in
  let a8 = n * 11 + 8 in
  let a9 = n * 12 + 9 in
  let a10 = n * 13 + 10 in
  let a11 = n * 14 + 11 in
  let a12 = n * 15 + 12 in
  let a13 = n * 16 + 13 in
  let a14 = n * 17 + 14 in
  let a15 = n * 18 + 15 in
  let fn = float_of_int n in
  let x0 = fn *. 1.25 in
  let x1 = fn *. 2.25 in
  let x2 = fn *. 3.25 in
  let x3 = fn *. 4.25 in
  let x4 = fn *. 5.25 in
  let x5 = fn *. 6.25 in
  let x6 = fn *. 7.25 in
  let x7 = fn *. 8.25 in
  let x8 = fn *. 9.25 in
  let x9 = fn *. 10.25 in
  let x10 = fn *. 11.25 in
  let x11 = fn *. 12.25 in
  let x12 = fn *. 13.25 in
  let x13 = fn *. 14.25 in
  let x14 = fn *. 15.25 in
  let x15 = fn *. 16.25 in
  let x16 = fn *. 17.25 in
  let x17 = fn *. 18.25 in
  let x18 = fn *. 19.25 in
  let x19 = fn *. 20.25 in
  let x20 = fn *. 21.25 in
  let x21 = fn *. 22.25 in
  let x22 = fn *. 23.25 in
  let x23 = fn *. 24.25 in
  let x24 = fn *. 25.25 in
  let x25 = fn *. 26.25 in
  let x26 = fn *. 27.25 in
  let x27 = fn *. 28.25 in
  let x28 = fn *. 29.25 in
  let x29 = fn *. 30.25 in
  let r = ref 0 in
  for i = 1 to 2_000_000 do
    match Sys.opaque_identity (Some i) with Some j -> r := !r + j | None -> ()
  done;
  let s = a0 * 1 + a1 * 2 + a2 * 3 + a3 * 4 + a4 * 5 + a5 * 6 + a6 * 7
   + a7 * 8 + a8 * 9 + a9 * 10 + a10 * 11 + a11 * 12 + a12 * 13 + a13 * 14
   + a14 * 15 + a15 * 16 in
  let t = x0 *. 1. +. x1 *. 2. +. x2 *. 3. +. x3 *. 4. +. x4 *. 5. +. x5 *. 6.
   +. x6 *. 7. +. x7 *. 8. +. x8 *. 9. +. x9 *. 10. +. x10 *. 11.
   +. x11 *. 12. +. x12 *. 13. +. x13 *. 14. +. x14 *. 15. +. x15 *. 16.
   +. x16 *. 17. +. x17 *. 18. +. x18 *. 19. +. x19 *. 20. +. x20 *. 21.
   +. x21 *. 22. +. x22 *. 23. +. x23 *. 24. +. x24 *. 25. +. x25 *. 26.
   +. x26 *. 27. +. x27 *. 28. +. x28 *. 29. +. x29 *. 30. in
  Printf.sprintf "ints=%d floats=%h loop=%d" s t !r

(* The first call to caml_call_realloc_stack *)
let rec deep d a0 a1 a2 a3 a4 a5 a6 =
  if d = 0 then a0 + 2*a1 + 3*a2 + 4*a3 + 5*a4 + 6*a5 + 7*a6
  else
    let r = deep (d - 1) a0 a1 a2 a3 a4 a5 a6 in
    r + 0 * d

let stack n =
  Printf.sprintf "sum=%d"
    (deep 100_000 n (n+1) (n+2) (n+3) (n+4) (n+5) (n+6))

(* The first call to a function with arguments beyond the tenth register *)
let[@inline never] many a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 =
  a0 + 2*a1 + 3*a2 + 4*a3 + 5*a4 + 6*a5 + 7*a6 + 8*a7 + 9*a8
  + 10*a9 + 11*a10 + 12*a11 + 13*a12 + 14*a13

let args n =
  Printf.sprintf "sum=%d"
    (many n (n+1) (n+2) (n+3) (n+4) (n+5) (n+6) (n+7) (n+8) (n+9)
       (n+10) (n+11) (n+12) (n+13))

(* The first effect, performed on a new fiber *)
type _ Effect.t += E : int Effect.t

let perform_once n =
  let result =
    try Effect.perform E + n with
    | effect E, k -> Effect.Deep.continue k 41
  in
  Printf.sprintf "result=%d" result

let () =
  Callback.register "regs" regs;
  Callback.register "stack" stack;
  Callback.register "args" args;
  Callback.register "effect" perform_once
