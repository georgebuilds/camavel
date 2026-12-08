module Pw = Camavel.Auth.Password

let test_argon2id_phc () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let pool = Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr in
  let h1 =
    match Pw.hash ~pool "correct horse battery staple" with
    | Ok h -> h
    | Error _ -> Alcotest.fail "Expected OWASP hash to succeed"
  in
  let h2 =
    match Pw.hash ~pool "correct horse battery staple" with
    | Ok h -> h
    | Error _ -> Alcotest.fail "Expected second OWASP hash to succeed"
  in
  let s1 = Pw.to_phc_string h1 in
  let s2 = Pw.to_phc_string h2 in
  Alcotest.(check bool)
    "PHC prefix matches OWASP m=19456,t=2,p=1" true
    (String.starts_with ~prefix:"$argon2id$v=19$m=19456,t=2,p=1$" s1);
  Alcotest.(check bool)
    "distinct 16-byte CSPRNG salts produce distinct hashes" true
    (not (String.equal s1 s2));
  (* Verify interoperability with upstream libargon2 verify *)
  (match
     Argon2.verify ~encoded:s1 ~pwd:"correct horse battery staple"
       ~kind:Argon2.ID
   with
  | Ok true -> ()
  | Ok false -> Alcotest.fail "Upstream Argon2.ID.verify returned false"
  | Error code ->
      Alcotest.fail
        ("Upstream Argon2.ID.verify error: " ^ Argon2.ErrorCodes.message code));
  (* Verify our constant-time Eqaf verification *)
  Alcotest.(check (result bool string))
    "correct password verifies true" (Ok true)
    (Pw.verify ~pool ~encoded:s1 "correct horse battery staple"
    |> Result.map_error (Format.asprintf "%a" Pw.pp_error));
  Alcotest.(check (result bool string))
    "wrong password verifies false" (Ok false)
    (Pw.verify ~pool ~encoded:s1 "correct horse battery staplE"
    |> Result.map_error (Format.asprintf "%a" Pw.pp_error));
  (* Verify redaction in pp_encoded_hash *)
  Alcotest.(check string)
    "pp_encoded_hash redacts" "<ARGON2ID_HASH>"
    (Format.asprintf "%a" Pw.pp_encoded_hash h1);
  (* Verify of_phc_string roundtrip and invalid PHC rejection *)
  Alcotest.(check bool)
    "of_phc_string accepts valid PHC" true
    (Result.is_ok (Pw.of_phc_string s1));
  Alcotest.(check bool)
    "of_phc_string rejects argon2i" true
    (match
       Pw.of_phc_string
         "$argon2i$v=19$m=19456,t=2,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
     with
    | Error (`Unsupported_algorithm "argon2i") -> true
    | _ -> false);
  Alcotest.(check bool)
    "of_phc_string rejects version 16" true
    (match
       Pw.of_phc_string
         "$argon2id$v=16$m=19456,t=2,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
     with
    | Error (`Unsupported_version 16) -> true
    | _ -> false);
  List.iter
    (fun bad ->
      match Pw.of_phc_string bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("malformed PHC accepted: " ^ bad))
    [
      "";
      "not-a-phc";
      "$argon2id$v=19";
      "$argon2id$v=19$m=19456,t=2,p=1";
      "$argon2id$v=19$m=abc,t=2,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
      "$argon2id$v=19$m=19456,t=2,p=1$***$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
      "$argon2id$v=19$m=19456,t=2,p=1$AAAAAAAAAAAAAAAAAAAAAA$short";
      "$argon2id$v=19$m=19456,t=2,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA$extra";
      "$argon2id$v=19$m=19456,t=2,p=1$AAAAAAAAAAAAAAAAAAAAAA$AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA$";
    ];
  (match
     Pw.verify ~pool ~encoded:"not-a-phc" "correct horse battery staple"
   with
  | Error `Malformed_phc -> ()
  | _ -> Alcotest.fail "verify accepted malformed PHC");
  (* Verify needs_rehash detection *)
  Alcotest.(check bool)
    "OWASP hash does not need rehash for OWASP target" false
    (Pw.needs_rehash s1);
  let legacy_cost =
    {
      Pw.m_cost_kib = 1024;
      t_cost = 1;
      parallelism = 1;
      hash_len = 32;
      salt_len = 16;
    }
  in
  let legacy_hash =
    match Pw.hash ~pool ~cost:legacy_cost "correct horse battery staple" with
    | Ok h -> Pw.to_phc_string h
    | Error _ -> Alcotest.fail "Expected legacy cost hash to succeed"
  in
  Alcotest.(check bool)
    "legacy hash flags needs_rehash against OWASP" true
    (Pw.needs_rehash legacy_hash);
  Alcotest.(check bool)
    "malformed hash flags needs_rehash" true
    (Pw.needs_rehash "not-a-phc-string")

let test_executor_pool_nonblocking () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let main_domain_id = (Domain.self () :> int) in
  let pool = Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr in
  (* Warm up worker domains *)
  ignore (Pw.make_dummy_hash ~pool ());
  let worker_ids = ref [] in
  let done_flag = Atomic.make false in
  let jitters_rev = ref [] in
  let max_jitter_ms = ref 0.0 in
  let tick_count = ref 0 in
  let hashes_done = ref 0 in
  Eio.Fiber.both
    (fun () ->
      let clock = stdenv#clock in
      while not (Atomic.get done_flag) do
        let t0 = Eio.Time.now clock in
        Eio.Time.sleep clock 0.005;
        let t1 = Eio.Time.now clock in
        let jitter_ms = max 0.0 ((t1 -. t0 -. 0.005) *. 1000.0) in
        jitters_rev := jitter_ms :: !jitters_rev;
        if jitter_ms > !max_jitter_ms then max_jitter_ms := jitter_ms;
        incr tick_count
      done)
    (fun () ->
      Fun.protect
        ~finally:(fun () -> Atomic.set done_flag true)
        (fun () ->
          let tasks =
            List.init 4 (fun i () ->
                let pwd = Printf.sprintf "concurrent-password-%d-secret" i in
                match Pw.hash ~pool pwd with
                | Ok h ->
                    (match Pw.last_worker_domain_id_for_test () with
                    | Some wid -> worker_ids := wid :: !worker_ids
                    | None -> ());
                    Alcotest.(check (result bool string))
                      "concurrent verify ok" (Ok true)
                      (Pw.verify ~pool ~encoded:(Pw.to_phc_string h) pwd
                      |> Result.map_error (Format.asprintf "%a" Pw.pp_error));
                    incr hashes_done
                | Error _ -> Alcotest.fail "Concurrent hash failed")
          in
          Eio.Fiber.all tasks));
  Alcotest.(check int) "all 4 concurrent hashes completed" 4 !hashes_done;
  Alcotest.(check bool)
    "worker domain IDs recorded and distinct from HTTP domain" true
    (!worker_ids <> []
    && List.for_all (fun wid -> wid <> main_domain_id) !worker_ids);
  let sorted_jitters = List.sort Float.compare !jitters_rev in
  let median_jitter_ms =
    match sorted_jitters with
    | [] -> 0.0
    | xs -> List.nth xs (List.length xs / 2)
  in
  let is_ci =
    match Sys.getenv_opt "CI" with
    | Some ("true" | "1" | "TRUE") -> true
    | _ -> false
  in
  let max_bound_ms = if is_ci then 2000.0 else 25.0 in
  Alcotest.(check bool)
    (Printf.sprintf
       "5ms ticker median jitter (%.2f ms) < 25.0 ms and max (%.2f ms) < %.1f \
        ms (ticks=%d)"
       median_jitter_ms !max_jitter_ms max_bound_ms !tick_count)
    true
    (!tick_count >= 1 && median_jitter_ms < 25.0
    && !max_jitter_ms < max_bound_ms);
  Printf.printf
    "[executor_pool_nonblocking] main_domain=%d worker_domains=%s ticks=%d \
     median_jitter_ms=%.2f max_jitter_ms=%.2f\n\
     %!"
    main_domain_id
    (String.concat "," (List.map string_of_int !worker_ids))
    !tick_count median_jitter_ms !max_jitter_ms

let test_verify_or_dummy_and_bounds () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let pool = Eio.Executor_pool.create ~sw ~domain_count:2 stdenv#domain_mgr in
  let fast_cost =
    {
      Pw.m_cost_kib = 1024;
      t_cost = 1;
      parallelism = 1;
      hash_len = 32;
      salt_len = 16;
    }
  in
  (* Length bounds and UTF-8 / space preservation *)
  Alcotest.(check bool)
    "11-byte password rejected Too_short" true
    (match Pw.validate_plain "12345678901" with
    | Error (`Too_short { min_bytes = 12; actual_bytes = 11 }) -> true
    | _ -> false);
  Alcotest.(check bool)
    "12-byte password accepted" true
    (Result.is_ok (Pw.validate_plain "123456789012"));
  Alcotest.(check bool)
    "128-byte password accepted" true
    (Result.is_ok (Pw.validate_plain (String.make 128 'a')));
  Alcotest.(check bool)
    "129-byte password rejected Too_long" true
    (match Pw.validate_plain (String.make 129 'a') with
    | Error (`Too_long { max_bytes = 128; actual_bytes = 129 }) -> true
    | _ -> false);
  Alcotest.(check bool)
    "null byte rejected" true
    (match Pw.validate_plain "valid-pass\x00word-123" with
    | Error `Contains_null_byte -> true
    | _ -> false);
  let unicode_with_spaces = "  caf\xc3\xa9  passphrase  \xf0\x9f\x90\xaa  " in
  Alcotest.(check (result string string))
    "spaces and Unicode preserved verbatim" (Ok unicode_with_spaces)
    (Pw.validate_plain unicode_with_spaces
    |> Result.map_error (Format.asprintf "%a" Pw.pp_plain_error));
  let h_unicode =
    match Pw.hash ~pool ~cost:fast_cost unicode_with_spaces with
    | Ok h -> h
    | Error _ -> Alcotest.fail "Unicode password hash failed"
  in
  Alcotest.(check (result bool string))
    "Unicode + spaces verifies exact match" (Ok true)
    (Pw.verify ~pool ~encoded:(Pw.to_phc_string h_unicode) unicode_with_spaces
    |> Result.map_error (Format.asprintf "%a" Pw.pp_error));
  Alcotest.(check (result bool string))
    "trimmed Unicode password does not match" (Ok false)
    (Pw.verify ~pool
       ~encoded:(Pw.to_phc_string h_unicode)
       (String.trim unicode_with_spaces)
    |> Result.map_error (Format.asprintf "%a" Pw.pp_error));
  (* Oversized input safely rejected without crashing worker domains *)
  let huge_pwd = String.make 10_000 'z' in
  Alcotest.(check (result bool string))
    "oversized 10KB verify returns Ok false cleanly" (Ok false)
    (Pw.verify ~pool ~encoded:(Pw.to_phc_string h_unicode) huge_pwd
    |> Result.map_error (Format.asprintf "%a" Pw.pp_error));
  (* Dummy hash execution on unknown user *)
  let dummy = Pw.make_dummy_hash ~pool ~cost:fast_cost () in
  let unknown_res =
    Pw.verify_user_or_dummy ~pool ~dummy_hash:dummy ~stored_hash:None
      "some-candidate-password"
  in
  Alcotest.(check bool)
    "verify_user_or_dummy returns false for None" false unknown_res;
  let known_ok =
    Pw.verify_user_or_dummy ~pool ~dummy_hash:dummy
      ~stored_hash:(Some (Pw.to_phc_string h_unicode))
      unicode_with_spaces
  in
  Alcotest.(check bool)
    "verify_user_or_dummy returns true for matching Some" true known_ok;
  let known_bad =
    Pw.verify_user_or_dummy ~pool ~dummy_hash:dummy
      ~stored_hash:(Some (Pw.to_phc_string h_unicode))
      "wrong-candidate-password"
  in
  Alcotest.(check bool)
    "verify_user_or_dummy returns false for mismatching Some" false known_bad

let () =
  Alcotest.run "test_auth_password"
    [
      ( "Argon2id_phc",
        [
          Alcotest.test_case
            "OWASP PHC encoding, Eqaf verify, redaction, rehash" `Quick
            test_argon2id_phc;
        ] );
      ( "Executor_pool_nonblocking",
        [
          Alcotest.test_case
            "4 concurrent OWASP hashes offloaded with low jitter" `Quick
            test_executor_pool_nonblocking;
        ] );
      ( "Verify_or_dummy_and_bounds",
        [
          Alcotest.test_case
            "plain bounds, UTF-8 preservation, oversized, dummy" `Quick
            test_verify_or_dummy_and_bounds;
        ] );
    ]
