(* MIT License. Retention policy, pruning, and scheduler task for Camavel Facture.
   Not affiliated with, endorsed by, or sponsored by Stripe, Inc. or Laravel Holdings Inc. *)

let default_webhook_retention_days = 90
let default_checkout_retention_days = 30

let positive_env name default =
  match Sys.getenv_opt name with
  | None -> default
  | Some raw -> (
      match int_of_string_opt (String.trim raw) with
      | Some value when value >= 1 && value <= 36_500 -> value
      | _ -> default)

let webhook_retention_days_from_env () =
  positive_env "FACTURE_WEBHOOK_RETENTION_DAYS" default_webhook_retention_days

let checkout_retention_days_from_env () =
  positive_env "FACTURE_CHECKOUT_RETENTION_DAYS" default_checkout_retention_days

type report = {
  dry_run : bool;
  webhook_days : int;
  checkout_days : int;
  webhook_cutoff : Ptime.t;
  checkout_cutoff : Ptime.t;
  webhook_events : int;
  expired_checkouts : int;
  preserved_paid_history : bool;
}

let format_cutoff = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6

let report_to_yojson (report : report) =
  `Assoc
    [
      ("dryRun", `Bool report.dry_run);
      ("webhookDays", `Int report.webhook_days);
      ("checkoutDays", `Int report.checkout_days);
      ("webhookCutoff", `String (format_cutoff report.webhook_cutoff));
      ("checkoutCutoff", `String (format_cutoff report.checkout_cutoff));
      ("eligibleWebhookEvents", `Int report.webhook_events);
      ("eligibleExpiredCheckouts", `Int report.expired_checkouts);
      ( "prunedWebhookEvents",
        `Int (if report.dry_run then 0 else report.webhook_events) );
      ( "prunedExpiredCheckouts",
        `Int (if report.dry_run then 0 else report.expired_checkouts) );
      ("preservedPaidHistory", `Bool report.preserved_paid_history);
    ]

let pp_report fmt (report : report) =
  Format.fprintf fmt
    "%s %d webhook event row(s) and %d expired unpaid checkout row(s); webhook \
     retention %d day(s) (cutoff %s), checkout retention %d day(s) (cutoff %s)"
    (if report.dry_run then "Would prune" else "Pruned")
    report.webhook_events report.expired_checkouts report.webhook_days
    (format_cutoff report.webhook_cutoff)
    report.checkout_days
    (format_cutoff report.checkout_cutoff)

let prune_webhook_events tx ~now ~retention_days =
  match Store.retention_cutoff ~now ~retention_days with
  | None ->
      Error
        (`Invalid_retention
           "webhook retention days must be positive and give a supported cutoff")
  | Some cutoff -> Ok (Store.prune_webhook_events_tx tx ~cutoff)

let prune_expired_checkouts tx ~now ~retention_days =
  match Store.retention_cutoff ~now ~retention_days with
  | None ->
      Error
        (`Invalid_retention
           "checkout retention days must be positive and give a supported \
            cutoff")
  | Some cutoff -> Ok (Store.prune_expired_checkouts_tx tx ~cutoff)

let run ~pool ~now ?(webhook_days = default_webhook_retention_days)
    ?(checkout_days = default_checkout_retention_days) ~dry_run () =
  match
    ( Store.retention_cutoff ~now ~retention_days:webhook_days,
      Store.retention_cutoff ~now ~retention_days:checkout_days )
  with
  | None, _ ->
      Error
        (`Invalid_retention
           "webhook retention days must be positive and give a supported cutoff")
  | _, None ->
      Error
        (`Invalid_retention
           "checkout retention days must be positive and give a supported \
            cutoff")
  | Some webhook_cutoff, Some checkout_cutoff -> (
      let base =
        {
          dry_run;
          webhook_days;
          checkout_days;
          webhook_cutoff;
          checkout_cutoff;
          webhook_events = 0;
          expired_checkouts = 0;
          preserved_paid_history = true;
        }
      in
      if dry_run then
        let webhook_events =
          Store.count_prunable_webhook_events pool ~cutoff:webhook_cutoff
        in
        let expired_checkouts =
          Store.count_prunable_expired_checkouts pool ~cutoff:checkout_cutoff
        in
        Ok { base with webhook_events; expired_checkouts }
      else
        match
          Camavel_db.Tx.transaction pool (fun tx ->
              let webhook_events =
                Store.prune_webhook_events_tx tx ~cutoff:webhook_cutoff
              in
              let expired_checkouts =
                Store.prune_expired_checkouts_tx tx ~cutoff:checkout_cutoff
              in
              Ok (webhook_events, expired_checkouts))
        with
        | Ok (webhook_events, expired_checkouts) ->
            Ok { base with webhook_events; expired_checkouts }
        | Error () -> Error `Transaction_failed
        | exception Camavel_db.Error.Db_error _ -> Error `Transaction_failed)

let schedule_task ?(name = "facture.prune")
    ?(schedule = Camavel.Schedule.Cron.parse_exn "0 3 * * *")
    ?(webhook_days = default_webhook_retention_days)
    ?(checkout_days = default_checkout_retention_days) () =
  Camavel.Schedule.Task.inline ~name
    ~description:
      "Prune processed/ignored billing webhook ledger rows and expired unpaid \
       checkout reservations."
    ~overlap:(Camavel.Schedule.Without_overlapping { lease_s = 300 })
    ~schedule
    (fun (env : Camavel.Env.t) ->
      let now =
        match Ptime.of_float_s (Eio.Time.now env.clock) with
        | Some t -> t
        | None -> Ptime.epoch
      in
      match
        run ~pool:env.db ~now ~webhook_days ~checkout_days ~dry_run:false ()
      with
      | Ok _ -> Ok ()
      | Error (`Invalid_retention msg) -> Error msg
      | Error `Transaction_failed -> Error "facture prune transaction failed")
