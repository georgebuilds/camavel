(* MIT License. Internal: refuses one provider name for two identity sources. *)

val claim : Provider.config -> (unit, string) result
(** Binds [provider_id] to the issuer, or to the UserInfo endpoint when the
    configuration does not use ID tokens, until the process ends. The same pair
    can be claimed again. Configurations with [allow_insecure_http_for_tests]
    are not recorded. *)
