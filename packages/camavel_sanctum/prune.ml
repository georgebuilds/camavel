(* MIT License. Retention policy and pruning for token rows and events. *)

let default_retention_days = 30
let default_event_retention_days = 365

let positive_env name default =
  match Sys.getenv_opt name with
  | None -> default
  | Some raw -> (
      match int_of_string_opt (String.trim raw) with
      | Some value when value >= 1 && value <= max_int / 86_400 -> value
      | _ -> default)

let retention_days_from_env () =
  positive_env "SANCTUM_RETENTION_DAYS" default_retention_days

let event_retention_days_from_env () =
  positive_env "SANCTUM_EVENT_RETENTION_DAYS" default_event_retention_days

type report = {
  dry_run : bool;
  retention_days : int;
  event_retention_days : int;
  token_cutoff : Ptime.t;
  event_cutoff : Ptime.t;
  tokens : int;
  events : int;
}

let format_cutoff = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:6

let report_to_yojson (report : report) =
  `Assoc
    [
      ("dryRun", `Bool report.dry_run);
      ("retentionDays", `Int report.retention_days);
      ("eventRetentionDays", `Int report.event_retention_days);
      ("tokenCutoff", `String (format_cutoff report.token_cutoff));
      ("eventCutoff", `String (format_cutoff report.event_cutoff));
      ("tokens", `Int report.tokens);
      ("events", `Int report.events);
    ]

let pp_report fmt (report : report) =
  Format.fprintf fmt
    "%s %d token row(s) and %d event row(s); retention %d day(s), events %d \
     day(s), token cutoff %s, event cutoff %s"
    (if report.dry_run then "Would prune" else "Pruned")
    report.tokens report.events report.retention_days
    report.event_retention_days
    (format_cutoff report.token_cutoff)
    (format_cutoff report.event_cutoff)

let run ~pool ~now ?(retention_days = default_retention_days)
    ?(event_retention_days = default_event_retention_days) ~dry_run () =
  let cutoff days =
    if days < 1 then None else Store.retention_cutoff ~now ~retention_days:days
  in
  match (cutoff retention_days, cutoff event_retention_days) with
  | None, _ ->
      Error
        (`Invalid_retention
           "retention days must be positive and give a supported cutoff")
  | _, None ->
      Error
        (`Invalid_retention
           "event retention days must be positive and give a supported cutoff")
  | Some token_cutoff, Some event_cutoff -> (
      let base =
        {
          dry_run;
          retention_days;
          event_retention_days;
          token_cutoff;
          event_cutoff;
          tokens = 0;
          events = 0;
        }
      in
      if dry_run then
        let tokens, events =
          Store.count_prunable pool ~now ~retention_days ~event_retention_days
        in
        Ok { base with tokens; events }
      else
        match
          Camavel_db.Tx.transaction pool (fun tx ->
              let tokens = Store.prune tx ~now ~retention_days in
              let events =
                Store.prune_events tx ~now ~retention_days:event_retention_days
              in
              Ok (tokens, events))
        with
        | Ok (tokens, events) -> Ok { base with tokens; events }
        | Error () -> Error `Transaction_failed
        | exception Camavel_db.Error.Db_error _ -> Error `Transaction_failed)
