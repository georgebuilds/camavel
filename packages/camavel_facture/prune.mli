(** Retention policy, dual-dialect pruning, and scheduler task for Camavel
    Facture.

    Prunes terminal ([processed] and [ignored]) [billing_webhook_events] rows
    older than the webhook retention cutoff (default 90 days, 30x Stripe's
    72-hour retry window) and unpaid expired [billing_checkout_sessions]
    reservations older than the checkout retention cutoff (default 30 days).
    Paid and completed checkout audit rows, subscriptions, and invoice records
    are always preserved.

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

(** {1 Policy} *)

val default_webhook_retention_days : int
(** Equal to [90]. *)

val default_checkout_retention_days : int
(** Equal to [30]. *)

val webhook_retention_days_from_env : unit -> int
(** Reads [FACTURE_WEBHOOK_RETENTION_DAYS], falling back to
    {!default_webhook_retention_days} when unset, non-numeric, or out of range.
*)

val checkout_retention_days_from_env : unit -> int
(** Reads [FACTURE_CHECKOUT_RETENTION_DAYS], falling back to
    {!default_checkout_retention_days} when unset, non-numeric, or out of range.
*)

(** {1 Report} *)

type report = {
  dry_run : bool;
  webhook_days : int;
  checkout_days : int;
  webhook_cutoff : Ptime.t;
  checkout_cutoff : Ptime.t;
  webhook_events : int;
      (** Eligible webhook rows on a dry run, or deleted rows on a real run. *)
  expired_checkouts : int;
      (** Eligible unpaid expired checkouts on a dry run, or deleted rows on a
          real run. *)
  preserved_paid_history : bool;
}

val report_to_yojson : report -> Yojson.Safe.t
val pp_report : Format.formatter -> report -> unit

(** {1 Pruning operations} *)

val prune_webhook_events :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  retention_days:int ->
  (int, [ `Invalid_retention of string ]) result
(** Deletes terminal ([processed] or [ignored]) [billing_webhook_events] rows
    older than [retention_days] inside [tx]. *)

val prune_expired_checkouts :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  retention_days:int ->
  (int, [ `Invalid_retention of string ]) result
(** Deletes unpaid expired [billing_checkout_sessions] rows older than
    [retention_days] inside [tx], preserving all paid and completed rows. *)

val run :
  pool:Camavel_db.Pool.t ->
  now:Ptime.t ->
  ?webhook_days:int ->
  ?checkout_days:int ->
  dry_run:bool ->
  unit ->
  (report, [ `Invalid_retention of string | `Transaction_failed ]) result
(** Evaluates or executes both retention predicates. On a real run
    ([dry_run:false]), both deletes execute atomically in one transaction. *)

(** {1 Scheduler integration} *)

val schedule_task :
  ?name:string ->
  ?schedule:Camavel.Schedule.Cron.t ->
  ?webhook_days:int ->
  ?checkout_days:int ->
  unit ->
  Camavel.Schedule.Task.t
(** Returns a non-overlapping [Camavel.Schedule.Task.t] (default daily at 03:00
    UTC) suitable for registering in an application's schedule kernel. *)
