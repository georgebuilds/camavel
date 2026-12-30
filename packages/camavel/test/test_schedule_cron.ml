module Cron = Camavel.Schedule.Cron
module Tz = Camavel.Schedule.Timezone

let ptime_of_rfc3339 s =
  match Ptime.of_rfc3339 s with
  | Ok (pt, _, _) -> pt
  | Error _ -> Alcotest.fail ("Invalid RFC3339 test timestamp: " ^ s)

let rfc3339_of_ptime pt = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:0 pt

let test_cron_parser_helpers_and_rules () =
  (* Built-in helpers and canonical strings *)
  Alcotest.(check string)
    "every_minute" "* * * * *"
    (Cron.to_canonical_string Cron.every_minute);
  Alcotest.(check string)
    "every_five_minutes" "*/5 * * * *"
    (Cron.to_canonical_string Cron.every_five_minutes);
  Alcotest.(check string)
    "every_fifteen_minutes" "*/15 * * * *"
    (Cron.to_canonical_string Cron.every_fifteen_minutes);
  Alcotest.(check string)
    "hourly_at_top" "0 * * * *"
    (Cron.to_canonical_string Cron.hourly_at_top);
  Alcotest.(check string)
    "daily_midnight" "0 0 * * *"
    (Cron.to_canonical_string Cron.daily_midnight);
  let h30 = Result.get_ok (Cron.hourly ~minute:30 ()) in
  Alcotest.(check string)
    "hourly 30" "30 * * * *"
    (Cron.to_canonical_string h30);
  let d = Result.get_ok (Cron.daily_at ~hour:4 ~minute:15) in
  Alcotest.(check string) "daily_at" "15 4 * * *" (Cron.to_canonical_string d);
  let w = Result.get_ok (Cron.weekly_on ~weekday:7 ~hour:9 ~minute:30) in
  Alcotest.(check string)
    "weekly_on 7->0" "30 9 * * 0"
    (Cron.to_canonical_string w);

  (* Named months and weekdays, 0 and 7 both Sunday *)
  let named = Cron.parse_exn "0 8 * JAN,DEC SUN" in
  let numeric = Cron.parse_exn "0 8 * 1,12 7" in
  Alcotest.(check bool) "named matches numeric" true (Cron.equal named numeric);
  Alcotest.(check bool)
    "Sunday Dec 6 2026 08:00Z is due" true
    (Cron.is_due named ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-12-06T08:00:42Z"));
  Alcotest.(check bool)
    "Monday Dec 7 2026 08:00Z is not due" false
    (Cron.is_due named ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-12-07T08:00:00Z"));

  (* Ranges, steps, comma lists *)
  let complex = Cron.parse_exn "0,30 9-17/2 1-5 * MON-FRI" in
  Alcotest.(check bool)
    "matches DOM=2 even on weekend (POSIX union)" true
    (Cron.is_due complex ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-05-02T09:30:00Z"));
  Alcotest.(check bool)
    "matches DOW=MON even when DOM=11 (POSIX union)" true
    (Cron.is_due complex ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-05-11T11:00:00Z"));
  Alcotest.(check bool)
    "does not match Sunday DOM=10" false
    (Cron.is_due complex ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-05-10T11:00:00Z"));

  (* Intersection when only one of DOM or DOW is restricted *)
  let dom_only = Cron.parse_exn "0 12 15 * *" in
  Alcotest.(check bool)
    "DOM=15 matches" true
    (Cron.is_due dom_only ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-05-15T12:00:00Z"));
  Alcotest.(check bool)
    "DOM=16 does not match" false
    (Cron.is_due dom_only ~tz:Tz.utc
       ~now:(ptime_of_rfc3339 "2026-05-16T12:00:00Z"));

  (* Leap-year Feb 29 search across 4 years *)
  let leap = Cron.parse_exn "0 12 29 2 *" in
  let next_leap =
    Cron.next_due_after leap ~tz:Tz.utc
      ~after:(ptime_of_rfc3339 "2024-02-29T12:00:00Z")
  in
  Alcotest.(check (option string))
    "leap year Feb 29 2024 -> Feb 29 2028" (Some "2028-02-29T12:00:00Z")
    (Option.map rfc3339_of_ptime next_leap);

  (* Impossible Feb 31 returns None *)
  let impossible = Cron.parse_exn "0 0 31 2 *" in
  Alcotest.(check (option string))
    "Feb 31 never due" None
    (Option.map rfc3339_of_ptime
       (Cron.next_due_after impossible ~tz:Tz.utc
          ~after:(ptime_of_rfc3339 "2026-01-01T00:00:00Z")));

  (* Structured parse_error on malformed expressions *)
  let bad_cases =
    [
      ("", `Field_count);
      ("* * * *", `Field_count);
      ("* * * * * *", `Field_count);
      ("60 * * * *", `Minute);
      ("*/0 * * * *", `Minute);
      ("10-5 * * * *", `Minute);
      ("1,,2 * * * *", `Minute);
      ("* 24 * * *", `Hour);
      ("* * 0 * *", `Day_of_month);
      ("* * 32 * *", `Day_of_month);
      ("* * * 13 *", `Month);
      ("* * * FOO *", `Month);
      ("* * * * 8", `Day_of_week);
    ]
  in
  List.iter
    (fun (expr, expected_field) ->
      match Cron.parse expr with
      | Ok _ -> Alcotest.fail ("Expected parse_error for: " ^ expr)
      | Error err ->
          Alcotest.(check bool)
            ("field matches for " ^ expr)
            true
            (err.field = expected_field);
          Alcotest.(check bool)
            "non-empty error string" true
            (String.length (Cron.parse_error_to_string err) > 0))
    bad_cases

let test_large_cron_step () =
  let cron = Cron.parse_exn (Printf.sprintf "1/%d 1 * * *" max_int) in
  Alcotest.(check string)
    "oversized step selects the first minute" "1 1 * * *"
    (Cron.to_canonical_string cron)

let test_cron_qcheck_500 () =
  let open QCheck2 in
  let field_gen ~min_v ~max_v =
    Gen.oneof
      [
        Gen.return "*";
        Gen.map
          (fun s -> Printf.sprintf "*/%d" s)
          (Gen.int_range 1 (max 2 ((max_v - min_v) / 2)));
        Gen.map string_of_int (Gen.int_range min_v max_v);
        Gen.bind (Gen.int_range min_v max_v) (fun a ->
            Gen.map
              (fun b -> Printf.sprintf "%d-%d" a b)
              (Gen.int_range a max_v));
        Gen.map2
          (fun a b -> Printf.sprintf "%d,%d" a b)
          (Gen.int_range min_v max_v)
          (Gen.int_range min_v max_v);
      ]
  in
  let cron_gen =
    Gen.map
      (fun (m, h, dom, mon, dow) ->
        Printf.sprintf "%s %s %s %s %s" m h dom mon dow)
      (Gen.tup5
         (field_gen ~min_v:0 ~max_v:59)
         (field_gen ~min_v:0 ~max_v:23)
         (field_gen ~min_v:1 ~max_v:28)
         (field_gen ~min_v:1 ~max_v:12)
         (field_gen ~min_v:0 ~max_v:6))
  in
  let prop =
    Test.make ~count:500 ~name:"cron canonical round-trip and next_due_after"
      (Gen.pair cron_gen (Gen.int_range 0 500_000))
      (fun (expr, offset_min) ->
        match Cron.parse expr with
        | Error _ -> false
        | Ok c -> (
            let canon = Cron.to_canonical_string c in
            match Cron.parse canon with
            | Error _ -> false
            | Ok c2 -> (
                if not (Cron.equal c c2) then false
                else
                  let base =
                    1_767_225_600.0 +. (float_of_int offset_min *. 60.0)
                  in
                  let after = Option.get (Ptime.of_float_s base) in
                  match Cron.next_due_after c ~tz:Tz.utc ~after with
                  | None -> false
                  | Some next_pt ->
                      Ptime.compare next_pt (Cron.minute_slot after) > 0
                      && Cron.is_due c ~tz:Tz.utc ~now:next_pt)))
  in
  Test.check_exn prop

let test_timezone_fixed_and_iana_dst () =
  (* Fixed offsets *)
  let tz_p2 = Result.get_ok (Tz.of_string "+02:00") in
  let tz_m6 = Result.get_ok (Tz.of_string "-06:00") in
  Alcotest.(check string) "+02:00 name" "+02:00" (Tz.name tz_p2);
  Alcotest.(check string) "-06:00 name" "-06:00" (Tz.name tz_m6);
  let daily_09 = Result.get_ok (Cron.daily_at ~hour:9 ~minute:0) in
  (* 09:00 +02:00 == 07:00 UTC *)
  Alcotest.(check bool)
    "07:00Z is 09:00+02:00" true
    (Cron.is_due daily_09 ~tz:tz_p2
       ~now:(ptime_of_rfc3339 "2026-06-10T07:00:00Z"));
  (* 09:00 -06:00 == 15:00 UTC *)
  Alcotest.(check bool)
    "15:00Z is 09:00-06:00" true
    (Cron.is_due daily_09 ~tz:tz_m6
       ~now:(ptime_of_rfc3339 "2026-06-10T15:00:00Z"));

  (* Validation rejects bad offsets and traversal *)
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("rejects invalid tz: " ^ bad)
        true
        (Result.is_error (Tz.of_string bad)))
    [ ""; "+15:00"; "-14:30"; "../etc/passwd"; "/etc/passwd"; "Mars/Olympus" ];

  (* IANA America/Chicago DST transitions (2026):
     Spring-forward: Sunday 2026-03-08 02:00 CST (-06:00, 08:00 UTC) -> 03:00 CDT (-05:00)
     Fall-back:      Sunday 2026-11-01 02:00 CDT (-05:00, 07:00 UTC) -> 01:00 CST (-06:00)
     Skip cleanly in minimal containers where tzdata (/usr/share/zoneinfo) is absent. *)
  if Sys.file_exists "/usr/share/zoneinfo/America/Chicago" then (
    let chicago = Result.get_ok (Tz.of_string "America/Chicago") in
    Alcotest.(check bool)
      "summer DST beyond the final explicit transition" true
      (Cron.is_due daily_09 ~tz:chicago
         ~now:(ptime_of_rfc3339 "2050-07-01T14:00:00Z"));
    Alcotest.(check string) "Chicago name" "America/Chicago" (Tz.name chicago);
    let daily_0230 = Result.get_ok (Cron.daily_at ~hour:2 ~minute:30) in
    let next_spring =
      Cron.next_due_after daily_0230 ~tz:chicago
        ~after:(ptime_of_rfc3339 "2026-03-08T07:00:00Z")
    in
    (* 2026-03-08 02:30 does not exist in America/Chicago; next is 2026-03-09 02:30 CDT = 07:30Z *)
    Alcotest.(check (option string))
      "spring-forward skips nonexistent 02:30 -> 2026-03-09T07:30:00Z"
      (Some "2026-03-09T07:30:00Z")
      (Option.map rfc3339_of_ptime next_spring);

    (* Fall-back repeated hour: 2026-11-01 01:30 occurs at 06:30Z (CDT) and 07:30Z (CST) *)
    let daily_0130 = Result.get_ok (Cron.daily_at ~hour:1 ~minute:30) in
    Alcotest.(check bool)
      "specific hour fires on FIRST occurrence 06:30Z (CDT)" true
      (Cron.is_due daily_0130 ~tz:chicago
         ~now:(ptime_of_rfc3339 "2026-11-01T06:30:00Z"));
    Alcotest.(check bool)
      "specific hour does NOT double-fire on SECOND occurrence 07:30Z (CST)"
      false
      (Cron.is_due daily_0130 ~tz:chicago
         ~now:(ptime_of_rfc3339 "2026-11-01T07:30:00Z"));
    let every_hour_30 = Result.get_ok (Cron.hourly ~minute:30 ()) in
    Alcotest.(check bool)
      "hourly * fires on FIRST occurrence 06:30Z" true
      (Cron.is_due every_hour_30 ~tz:chicago
         ~now:(ptime_of_rfc3339 "2026-11-01T06:30:00Z"));
    Alcotest.(check bool)
      "hourly * ALSO fires on SECOND occurrence 07:30Z" true
      (Cron.is_due every_hour_30 ~tz:chicago
         ~now:(ptime_of_rfc3339 "2026-11-01T07:30:00Z")));

  (* IANA Europe/London DST transitions (2026):
     Spring-forward: Sunday 2026-03-29 01:00 UTC -> 02:00 BST (+01:00)
     Fall-back:      Sunday 2026-10-25 01:00 UTC (02:00 BST -> 01:00 GMT) *)
  if Sys.file_exists "/usr/share/zoneinfo/Europe/London" then (
    let london = Result.get_ok (Tz.of_string "Europe/London") in
    let daily_0115 = Result.get_ok (Cron.daily_at ~hour:1 ~minute:15) in
    let next_london_spring =
      Cron.next_due_after daily_0115 ~tz:london
        ~after:(ptime_of_rfc3339 "2026-03-29T00:30:00Z")
    in
    (* 2026-03-29 01:15 skipped in London -> 2026-03-30 01:15 BST = 00:15 UTC *)
    Alcotest.(check (option string))
      "London spring-forward skips 01:15 -> 2026-03-30T00:15:00Z"
      (Some "2026-03-30T00:15:00Z")
      (Option.map rfc3339_of_ptime next_london_spring);
    Alcotest.(check bool)
      "London fall-back first 01:15 at 00:15Z (BST) fires" true
      (Cron.is_due daily_0115 ~tz:london
         ~now:(ptime_of_rfc3339 "2026-10-25T00:15:00Z"));
    Alcotest.(check bool)
      "London fall-back second 01:15 at 01:15Z (GMT) does not fire" false
      (Cron.is_due daily_0115 ~tz:london
         ~now:(ptime_of_rfc3339 "2026-10-25T01:15:00Z")))

let () =
  Alcotest.run "test_schedule_cron"
    [
      ( "Cron_parser_and_qcheck",
        [
          Alcotest.test_case
            "parser syntax, helpers, POSIX union, leap year, errors" `Quick
            test_cron_parser_helpers_and_rules;
          Alcotest.test_case "large positive step" `Quick test_large_cron_step;
          Alcotest.test_case "500-case QCheck2 round-trip and next_due_after"
            `Quick test_cron_qcheck_500;
        ] );
      ( "Timezone_and_dst",
        [
          Alcotest.test_case
            "UTC, fixed offsets, America/Chicago & Europe/London TZif DST"
            `Quick test_timezone_fixed_and_iana_dst;
        ] );
    ]
