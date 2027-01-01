(* MIT License. Internal: refuses one provider ID for two identity sources. *)

val claim : Provider.t -> (unit, string) result
(** Binds the provider's ID to its [userinfo_endpoint] and [token_endpoint]
    until the process ends. The same combination can be claimed again. Plain
    HTTP endpoints on a loopback address are not recorded. *)
