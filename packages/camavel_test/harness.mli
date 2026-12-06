val run_eio : (Eio_unix.Stdenv.base -> 'a) -> 'a

(**/**)

val current_stdenv : unit -> Eio_unix.Stdenv.base option
