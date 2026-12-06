(** Core [Eio_main.run] test runner helpers and current-environment accessors.
*)

(** {1 Test runtime} *)

val run_eio : (Eio_unix.Stdenv.base -> 'a) -> 'a

(**/**)

val current_stdenv : unit -> Eio_unix.Stdenv.base option
