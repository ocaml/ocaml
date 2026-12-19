(* TEST
 ocamldoc with html;
*)

(** Attributes in code blocks are not tags (#13990):
    {[ type t = int [@foo] [@@bar] ]}
*)

val x : int
(** A value.
    @return {[ x [@foo] ]}
    @since 1.0
*)
