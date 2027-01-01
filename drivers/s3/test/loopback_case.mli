(* MIT License. Alcotest cases that need IP sockets on the loopback address. *)

val test_case :
  string -> Alcotest.speed_level -> (unit -> unit) -> unit Alcotest.test_case
(** Like [Alcotest.test_case], but the case is reported as skipped where binding
    a loopback address fails with [EPERM]. Some package build sandboxes, such as
    opam's on macOS, deny IP sockets that way. Every other error still fails. *)
