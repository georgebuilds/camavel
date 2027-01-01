(* MIT License. Internal: refuses one provider ID for two identity sources. *)

val claim : Provider.t -> (unit, string) result
(** Binds the provider's ID to its [userinfo_endpoint] until the process ends.
    The same pair can be claimed again. Plain [http] endpoints are not recorded.
*)
