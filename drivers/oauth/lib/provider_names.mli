(* MIT License. Internal: refuses one provider name for two identity sources. *)

val claim : Provider.config -> (unit, string) result
(** Binds [provider_id] to its source until the process ends. The source is the
    issuer, or the UserInfo endpoint together with the token endpoint when the
    configuration does not use ID tokens. The same pair can be claimed again.
    Plain HTTP sources on a loopback address are not recorded when
    [allow_insecure_http_for_tests] is set. *)
