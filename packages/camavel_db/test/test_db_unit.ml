let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let skip_unless_sqlite_version_supported () =
  if not (Camavel_db.Pool.sqlite_version_supported ()) then (
    Printf.eprintf
      "SKIP: linked SQLite %s is older than %s (RETURNING is required)\n%!"
      (Camavel_db.Pool.sqlite_version ())
      Camavel_db.Pool.sqlite_minimum_version;
    Alcotest.skip ())

let test_sqlite_version_floor () =
  Alcotest.(check string)
    "minimum supported SQLite version" "3.35.0"
    Camavel_db.Pool.sqlite_minimum_version;
  Alcotest.(check bool)
    "linked SQLite version is human readable" true
    (let version = Camavel_db.Pool.sqlite_version () in
     String.length version >= 5 && String.contains version '.');
  (match Camavel_db.Pool.Internal.check_sqlite_version 3_034_001 with
  | () -> Alcotest.fail "SQLite 3.34.1 unexpectedly passed the version check"
  | exception Camavel_db.Error.Sqlite_version_too_old { current; minimum } ->
      Alcotest.(check string) "reported current version" "3.34.1" current;
      Alcotest.(check string) "reported minimum version" "3.35.0" minimum;
      let rendered =
        Printexc.to_string
          (Camavel_db.Error.Sqlite_version_too_old { current; minimum })
      in
      Alcotest.(check bool)
        "error names linked version" true
        (contains_sub rendered "3.34.1");
      Alcotest.(check bool)
        "error names required version" true
        (contains_sub rendered "3.35.0"));
  Camavel_db.Pool.Internal.check_sqlite_version 3_035_000;
  Camavel_db.Pool.Internal.check_sqlite_version 3_045_001;
  if not (Camavel_db.Pool.sqlite_version_supported ()) then
    Eio_main.run @@ fun stdenv ->
    Eio.Switch.run @@ fun sw ->
    let config =
      Camavel_db.Pool.default_config (Uri.of_string "sqlite3::memory:")
    in
    match
      Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock
        ~stdenv:(stdenv :> Eio_unix.Stdenv.base)
        ~config
        (fun _ -> ())
    with
    | () -> Alcotest.fail "unsupported SQLite pool unexpectedly opened"
    | exception Camavel_db.Error.Sqlite_version_too_old { current; minimum } ->
        Alcotest.(check string)
          "pool reports linked SQLite version"
          (Camavel_db.Pool.sqlite_version ())
          current;
        Alcotest.(check string) "pool reports minimum version" "3.35.0" minimum

let test_database_url_redaction () =
  match
    Camavel_db.Database_url.parse
      "postgresql://app:s3cr3t@127.0.0.1:5432/app_db?sslmode=disable"
  with
  | Error err -> Alcotest.fail (Camavel_db.Database_url.error_to_string err)
  | Ok url ->
      let redacted = Camavel_db.Database_url.to_redacted_string url in
      Alcotest.(check bool)
        "password redacted" false
        (String.contains redacted '3'
        && String.length redacted > 0
        &&
        let rec has sub s i =
          if i + String.length sub > String.length s then false
          else if String.sub s i (String.length sub) = sub then true
          else has sub s (i + 1)
        in
        has "s3cr3t" redacted 0);
      Alcotest.(check bool)
        "dialect is postgres" true
        (Camavel_db.Database_url.dialect url = Camavel_db.Dialect.Postgres)

let test_database_url_parse_and_redact_matrix () =
  let module U = Camavel_db.Database_url in
  List.iter
    (fun sep ->
      let value =
        U.redact_raw ("postgresql://user:private" ^ sep ^ "more@host/db")
      in
      Alcotest.(check bool)
        "delimiter in userinfo redacted" false
        (String.starts_with ~prefix:"postgresql://user:private" value))
    [ "/"; "?"; "#" ];
  let expect_error label raw check =
    match U.parse raw with
    | Ok _ -> Alcotest.fail (label ^ " unexpectedly parsed")
    | Error err -> check err
  in
  expect_error "empty" "" (function
    | `Empty -> ()
    | _ -> Alcotest.fail "expected Empty");
  expect_error "blank" "   " (function
    | `Empty -> ()
    | _ -> Alcotest.fail "expected Empty");
  expect_error "missing postgres host" "postgresql://" (function
    | `Missing_postgres_host _ -> ()
    | _ -> Alcotest.fail "expected Missing_postgres_host");
  expect_error "missing sqlite target" "sqlite3:" (function
    | `Missing_sqlite_target _ -> ()
    | _ -> Alcotest.fail "expected Missing_sqlite_target");
  expect_error "sqlite relative target" "sqlite3:relative.db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "postgres without slashes" "postgresql:host/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "unsupported scheme" "mysql://host/db" (function
    | `Unsupported_scheme _ -> ()
    | _ -> Alcotest.fail "expected Unsupported_scheme");
  expect_error "control characters" "postgresql://ho\nst/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "non numeric port" "postgresql://host:abc/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "empty port" "postgresql://host:/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "port zero" "postgresql://host:0/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "port too large" "postgresql://host:70000/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "unterminated ipv6" "postgresql://[::1/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "ipv6 trailing characters" "postgresql://[::1]x/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  expect_error "ipv6 empty port" "postgresql://[::1]:/db" (function
    | `Malformed_uri _ -> ()
    | _ -> Alcotest.fail "expected Malformed_uri");
  (match U.parse "sqlite::memory:" with
  | Ok url ->
      Alcotest.(check bool)
        "sqlite memory dialect" true
        (U.dialect url = Camavel_db.Dialect.Sqlite)
  | Error err -> Alcotest.fail (U.error_to_string err));
  (match U.parse "postgres://u:p@127.0.0.1:5432/db?password=secret&token=t" with
  | Error err -> Alcotest.fail (U.error_to_string err)
  | Ok url ->
      let fingerprint = U.non_secret_fingerprint_input url in
      Alcotest.(check bool)
        "fingerprint omits password" false
        (String.length fingerprint > 0
        &&
        let rec has sub s i =
          if i + String.length sub > String.length s then false
          else if String.sub s i (String.length sub) = sub then true
          else has sub s (i + 1)
        in
        has "secret" fingerprint 0 || has "token=t" fingerprint 0));
  let redacted =
    U.redact_raw
      "postgresql://user:supersecret@host:bad/db?password=p1&pass=p2&pwd=p3&sslpassword=p4&secret=p5&token=p6&api_key=p7&sslmode=require"
  in
  List.iter
    (fun secret ->
      Alcotest.(check bool)
        ("redacts " ^ secret) false
        (let rec has sub s i =
           if i + String.length sub > String.length s then false
           else if String.sub s i (String.length sub) = sub then true
           else has sub s (i + 1)
         in
         has secret redacted 0))
    [
      "supersecret";
      "password=p1";
      "pass=p2";
      "pwd=p3";
      "sslpassword=p4";
      "secret=p5";
      "token=p6";
      "api_key=p7";
    ];
  Alcotest.(check bool)
    "redaction keeps non-secret query" true
    (let rec has sub s i =
       if i + String.length sub > String.length s then false
       else if String.sub s i (String.length sub) = sub then true
       else has sub s (i + 1)
     in
     has "sslmode=require" redacted 0)

let test_sqlite_pool_ping_and_tx () =
  skip_unless_sqlite_version_supported ();
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let cfg =
    Camavel_db.Pool.default_config ~max_size:2
      (Uri.of_string "sqlite3::memory:")
  in
  Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock
    ~stdenv:(stdenv :> Eio_unix.Stdenv.base)
    ~config:cfg
    (fun pool ->
      (match Camavel_db.Pool.ping pool with
      | Ok latency_ms ->
          Alcotest.(check bool) "non-negative latency" true (latency_ms >= 0.0)
      | Error msg -> Alcotest.fail ("ping failed: " ^ msg));
      let req =
        Caqti_request.Infix.(
          (Caqti_type.unit ->! Caqti_type.int) @@ "SELECT 40 + 2")
      in
      let res =
        Camavel_db.Tx.transaction pool (fun tx ->
            let rows =
              Caqti_request.Infix.(
                (Caqti_type.unit ->* Caqti_type.int)
                @@ "SELECT 1 UNION ALL SELECT 2")
            in
            Alcotest.(check int)
              "stream count" 2
              (Camavel_db.Query.count_rows tx rows ());
            Ok (Camavel_db.Query.find ~name:"test_db_unit.select_42" tx req ()))
      in
      match res with
      | Ok n -> Alcotest.(check int) "40 + 2 = 42" 42 n
      | Error () -> Alcotest.fail "transaction failed")

let test_jobs_validation_and_backoff () =
  let module J = Camavel_db.Jobs in
  let make ?(name = "jobs.test") ?(queue = "default") ?(payload_version = 1)
      ?(upcasters = []) ?(max_attempts = 5) ?(lease_s = 30.0)
      ?(backoff = J.Fixed 1.0) () =
    J.make_spec ~name ~queue ~payload_version ~upcasters ~max_attempts ~lease_s
      ~backoff ~contract:Camavel_shared.Contract.string
      ~encode_json:(fun s -> `String s)
      ~decode_json:(function `String s -> Ok s | _ -> Error "string")
      ~handler:(fun _ _ -> Ok ())
      ()
  in
  let invalid label f =
    try
      ignore (f ());
      Alcotest.fail (label ^ " was accepted")
    with Invalid_argument _ -> ()
  in
  invalid "empty job name" (fun () -> make ~name:"" ());
  invalid "whitespace job name" (fun () -> make ~name:"   " ());
  invalid "invalid queue" (fun () -> make ~queue:"Bad Queue" ());
  invalid "zero payload version" (fun () -> make ~payload_version:0 ());
  invalid "zero max attempts" (fun () -> make ~max_attempts:0 ());
  invalid "zero lease" (fun () -> make ~lease_s:0.0 ());
  invalid "nan lease" (fun () -> make ~lease_s:Float.nan ());
  invalid "upcaster version too low" (fun () ->
      make ~payload_version:2 ~upcasters:[ (0, fun j -> Ok j) ] ());
  invalid "upcaster version too high" (fun () ->
      make ~payload_version:2 ~upcasters:[ (2, fun j -> Ok j) ] ());
  invalid "duplicate upcaster" (fun () ->
      make ~payload_version:3
        ~upcasters:[ (1, fun j -> Ok j); (1, fun j -> Ok j) ]
        ());
  let spec = make ~payload_version:2 ~upcasters:[ (1, fun j -> Ok j) ] () in
  J.validate_spec spec;
  Alcotest.(check int) "payload version" 2 spec.payload_version;

  Alcotest.(check bool)
    "fixed backoff finite" true
    (J.compute_backoff_s (J.Fixed 2.5) ~attempt:3 = 2.5);
  Alcotest.(check bool)
    "fixed backoff nan" true
    (J.compute_backoff_s (J.Fixed Float.nan) ~attempt:3 = 0.0);
  Alcotest.(check bool)
    "fixed backoff negative" true
    (J.compute_backoff_s (J.Fixed (-1.0)) ~attempt:1 = 0.0);
  let exp = J.Exponential { base_s = 1.0; max_s = 4.0; jitter = false } in
  Alcotest.(check bool)
    "exponential grows" true
    (J.compute_backoff_s exp ~attempt:1 = 1.0
    && J.compute_backoff_s exp ~attempt:2 = 2.0
    && J.compute_backoff_s exp ~attempt:3 = 4.0);
  Alcotest.(check bool)
    "exponential caps" true
    (J.compute_backoff_s exp ~attempt:99 = 4.0);
  let exp_nan =
    J.Exponential { base_s = Float.nan; max_s = Float.infinity; jitter = false }
  in
  Alcotest.(check bool)
    "exponential non-finite clamps to zero" true
    (J.compute_backoff_s exp_nan ~attempt:2 = 0.0);
  let exp_jitter =
    J.Exponential { base_s = 2.0; max_s = 10.0; jitter = true }
  in
  let half = J.compute_backoff_s ~rng:(fun _ -> 0.0) exp_jitter ~attempt:1 in
  let full = J.compute_backoff_s ~rng:(fun _ -> 100.0) exp_jitter ~attempt:1 in
  Alcotest.(check bool) "jitter half open" true (half = 1.0);
  Alcotest.(check bool) "jitter capped at 2x" true (full = 2.0);
  let nan_jitter =
    J.compute_backoff_s ~rng:(fun _ -> Float.nan) exp_jitter ~attempt:1
  in
  Alcotest.(check bool) "jitter nan falls back" true (nan_jitter = 1.0)

let test_pool_admin_error_paths () =
  let module P = Camavel_db.Pool in
  (match P.Admin.pg_exec ~conninfo:"not-a-conninfo" "SELECT 1" with
  | Error _ -> ()
  | Ok () -> Alcotest.fail "invalid pg conninfo accepted");
  (match P.Admin.pg_query_int ~conninfo:"not-a-conninfo" "SELECT 1" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "invalid pg query conninfo accepted");
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_pool_admin_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then
      if Sys.is_directory p then (
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        Unix.rmdir p)
      else Unix.unlink p
  in
  rm_rf dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let path = Filename.concat dir "db.sqlite3" in
      (match
         P.Admin.sqlite_exec_statements ~file_path:path
           [
             "CREATE TABLE t (id INTEGER PRIMARY KEY)";
             "INSERT INTO t VALUES (1)";
           ]
       with
      | Ok () -> ()
      | Error msg -> Alcotest.fail ("valid sqlite exec failed: " ^ msg));
      (match
         P.Admin.sqlite_exec_statements ~file_path:path [ "THIS IS NOT SQL" ]
       with
      | Error _ -> ()
      | Ok () -> Alcotest.fail "invalid sqlite SQL accepted");
      match
        P.Admin.sqlite_exec_statements
          ~file_path:(Filename.concat dir "missing/db.sqlite3")
          [ "SELECT 1" ]
      with
      | Error _ -> ()
      | Ok () -> Alcotest.fail "missing sqlite directory accepted")

let () =
  Alcotest.run "camavel_db_unit"
    [
      ( "unit",
        [
          Alcotest.test_case "database_url redaction" `Quick
            test_database_url_redaction;
          Alcotest.test_case "database_url parse and redact matrix" `Quick
            test_database_url_parse_and_redact_matrix;
          Alcotest.test_case "sqlite version floor enforcement" `Quick
            test_sqlite_version_floor;
          Alcotest.test_case "sqlite pool ping and tx" `Quick
            test_sqlite_pool_ping_and_tx;
          Alcotest.test_case "job spec validation and backoff" `Quick
            test_jobs_validation_and_backoff;
          Alcotest.test_case "Pool.Admin error paths" `Quick
            test_pool_admin_error_paths;
        ] );
    ]
