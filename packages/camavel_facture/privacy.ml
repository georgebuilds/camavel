(* MIT License. GDPR and CCPA billable unlinking helpers for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

type unlink_report = {
  unlinked : bool;
  owner_kind : string;
  owner_id : string;
  tombstone : string option;
  anonymized_at : Ptime.t;
}

let now_ptime clock =
  match Ptime.of_float_s (Eio.Time.now clock) with
  | Some t -> t
  | None -> Ptime.epoch

let rfc3339 t = Ptime.to_rfc3339 ~tz_offset_s:0 t

let unlink_billable_tx tx ~clock ~owner =
  let now = now_ptime clock in
  let tombstone = "erased:" ^ Camavel.Uuid_v7.generate_string ~clock () in
  ignore (Store.lock_customer_by_owner_tx tx owner);
  let unlinked = Store.unlink_billable tx ~owner ~tombstone ~now in
  {
    unlinked;
    owner_kind = Billable.owner_kind owner;
    owner_id = Billable.owner_id owner;
    tombstone = (if unlinked then Some tombstone else None);
    anonymized_at = now;
  }

let unlink_billable_with_report ~pool ~clock ~owner =
  match
    Camavel_db.Tx.transaction pool (fun tx ->
        Ok (unlink_billable_tx tx ~clock ~owner))
  with
  | Ok report -> report
  | Error () ->
      {
        unlinked = false;
        owner_kind = Billable.owner_kind owner;
        owner_id = Billable.owner_id owner;
        tombstone = None;
        anonymized_at = now_ptime clock;
      }

let unlink_billable ~pool ~clock ~owner =
  (unlink_billable_with_report ~pool ~clock ~owner).unlinked

let unlink_report_to_yojson (report : unlink_report) =
  `Assoc
    [
      ("unlinked", `Bool report.unlinked);
      ("ownerKind", `String report.owner_kind);
      ("ownerId", `String report.owner_id);
      ( "tombstone",
        match report.tombstone with Some t -> `String t | None -> `Null );
      ("anonymizedAt", `String (rfc3339 report.anonymized_at));
    ]

let pp_unlink_report fmt (report : unlink_report) =
  if report.unlinked then
    Format.fprintf fmt "Unlinked billing owner %s:%s (tombstone=%s, at=%s)"
      report.owner_kind report.owner_id
      (Option.value ~default:"none" report.tombstone)
      (rfc3339 report.anonymized_at)
  else
    Format.fprintf fmt "No active billing customer found for %s:%s"
      report.owner_kind report.owner_id
