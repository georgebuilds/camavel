(* Verifies camavel_db.pg_bytecode_shim prevents SIGSEGV on 6-argument
   PQsendQueryParams_stub_bc calls under ocamlrun bytecode mode. *)

let param_echo_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string int32 bool) ->! Caqti_type.(t3 string int32 bool))
    @@ "SELECT ?::text, (?::int4 + 1), NOT ?::bool")

let test_parameterized_pg_bytecode () =
  Camavel_db.ensure_bytecode_shim ();
  Camavel_test.Db_harness.with_postgres_pool (fun pool _uri ->
      let s, n, b =
        Camavel_db.Query.On_pool.find ~name:"test_pg_bytecode.echo_pool" pool
          param_echo_req ("camavel", 41l, false)
      in
      Alcotest.(check string) "echo string" "camavel" s;
      Alcotest.(check int32) "echo int32 + 1" 42l n;
      Alcotest.(check bool) "echo inverted bool" true b;
      let tx_res =
        Camavel_db.Tx.transaction pool (fun tx ->
            let s2, n2, b2 =
              Camavel_db.Query.find ~name:"test_pg_bytecode.echo_tx" tx
                param_echo_req ("bytecode", 99l, true)
            in
            Ok (s2, n2, b2))
      in
      match tx_res with
      | Ok (s2, n2, b2) ->
          Alcotest.(check string) "tx string" "bytecode" s2;
          Alcotest.(check int32) "tx int32 + 1" 100l n2;
          Alcotest.(check bool) "tx inverted bool" false b2
      | Error () -> Alcotest.fail "Unexpected transaction error")

let () =
  Alcotest.run "pg_bytecode_shim"
    [
      ( "bytecode",
        [
          Alcotest.test_case "parameterized PG 16 queries under ocamlrun" `Quick
            test_parameterized_pg_bytecode;
        ] );
    ]
