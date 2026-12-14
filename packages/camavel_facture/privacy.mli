(** GDPR and CCPA billable owner unlinking helpers for Camavel Facture.

    Anonymizes local [billing_customers] rows by clearing [user_id] and cached
    non-sensitive payment-method display fields ([pm_*]), clearing [user_id] on
    associated [billing_checkout_sessions], replacing [owner_id] with an
    irreversible UUIDv7 tombstone, and stamping [anonymized_at]. Non-PII
    financial and invoice audit references remain intact, delayed
    [customer.updated] webhooks cannot overwrite an anonymized row, and the
    original owner may re-register cleanly later.

    Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel
    Holdings Inc. *)

type unlink_report = {
  unlinked : bool;
  owner_kind : string;
  owner_id : string;
  tombstone : string option;
  anonymized_at : Ptime.t;
}

val unlink_billable_tx :
  Camavel_db.Tx.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  owner:Billable.owner ->
  unlink_report
(** Anonymizes the active billing customer for [owner] inside an existing
    application transaction (for example alongside deleting a [users] row). *)

val unlink_billable_with_report :
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  owner:Billable.owner ->
  unlink_report
(** Runs {!unlink_billable_tx} inside a dedicated transaction and returns the
    structured unlink report. *)

val unlink_billable :
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  owner:Billable.owner ->
  bool
(** Convenience wrapper returning [true] when an active billing customer row was
    unlinked and anonymized. *)

val unlink_report_to_yojson : unlink_report -> Yojson.Safe.t
val pp_unlink_report : Format.formatter -> unlink_report -> unit
