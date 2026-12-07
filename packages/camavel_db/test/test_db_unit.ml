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

let test_sqlite_pool_ping_and_tx () =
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
            Ok (Camavel_db.Query.find ~name:"test_db_unit.select_42" tx req ()))
      in
      match res with
      | Ok n -> Alcotest.(check int) "40 + 2 = 42" 42 n
      | Error () -> Alcotest.fail "transaction failed")

let () =
  Alcotest.run "camavel_db_unit"
    [
      ( "unit",
        [
          Alcotest.test_case "database_url redaction" `Quick
            test_database_url_redaction;
          Alcotest.test_case "sqlite pool ping and tx" `Quick
            test_sqlite_pool_ping_and_tx;
        ] );
    ]
