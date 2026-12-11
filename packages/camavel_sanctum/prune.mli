(** Retention policy and dual-dialect pruning for token rows and events. *)

(** {1 Policy} *)

val default_retention_days : int
(** Equal to [30]. A token row is removed this many days after it expires or is
    revoked. *)

val default_event_retention_days : int
(** Equal to [365]. Audit events outlive their token rows by their own period.
*)

val retention_days_from_env : unit -> int
(** Reads [SANCTUM_RETENTION_DAYS], falling back to
    {!val:default_retention_days} when unset, non-numeric, or below one. *)

val event_retention_days_from_env : unit -> int
(** Reads [SANCTUM_EVENT_RETENTION_DAYS], falling back to
    {!val:default_event_retention_days}. *)

(** {1 Report} *)

type report = {
  dry_run : bool;
  retention_days : int;
  event_retention_days : int;
  token_cutoff : Ptime.t;
  event_cutoff : Ptime.t;
  tokens : int;  (** Rows deleted, or rows that would be deleted when dry. *)
  events : int;
}

val report_to_yojson : report -> Yojson.Safe.t
val pp_report : Format.formatter -> report -> unit

(** {1 Run} *)

val run :
  pool:Camavel_db.Pool.t ->
  now:Ptime.t ->
  ?retention_days:int ->
  ?event_retention_days:int ->
  dry_run:bool ->
  unit ->
  (report, [ `Invalid_retention of string | `Transaction_failed ]) result
(** Deletes expired token rows whose expiry is older than the token retention
    window and revoked rows whose revocation is older than it, plus events older
    than the event window. With [dry_run:true] the same predicates are counted
    and nothing is deleted. Both deletes run in one transaction on a real run.
*)
