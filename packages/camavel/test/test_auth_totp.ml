module Totp = Camavel.Auth.Totp

let ptime_of_int64 (s : int64) : Ptime.t =
  let days = Int64.to_int (Int64.div s 86_400L) in
  let rem = Int64.rem s 86_400L in
  let span = Ptime.Span.of_d_ps (days, Int64.mul rem 1_000_000_000_000L) in
  match Option.bind span Ptime.of_span with
  | Some t -> t
  | None -> Alcotest.fail (Printf.sprintf "Invalid Ptime for %Ld" s)

let test_base32_rfc4648 () =
  let vectors =
    [
      ("", "", "");
      ("f", "MY", "MY======");
      ("fo", "MZXQ", "MZXQ====");
      ("foo", "MZXW6", "MZXW6===");
      ("foob", "MZXW6YQ", "MZXW6YQ=");
      ("fooba", "MZXW6YTB", "MZXW6YTB");
      ("foobar", "MZXW6YTBOI", "MZXW6YTBOI======");
    ]
  in
  List.iter
    (fun (raw, unpadded, padded) ->
      Alcotest.(check string)
        ("encode " ^ raw) unpadded (Totp.base32_encode raw);
      Alcotest.(check bool)
        ("decode unpadded " ^ unpadded)
        true
        (Totp.base32_decode unpadded = Ok raw);
      Alcotest.(check bool)
        ("decode lowercase " ^ unpadded)
        true
        (Totp.base32_decode (String.lowercase_ascii unpadded) = Ok raw);
      Alcotest.(check bool)
        ("decode padded " ^ padded)
        true
        (Totp.base32_decode padded = Ok raw))
    vectors;
  let invalid =
    [
      "M";
      "MZX";
      "MZXW6Y";
      "MZXW6===" ^ "=";
      "0189";
      "MZ=W6===";
      (* Non-zero trailing unused bits: 'MZ' has bottom 2 bits = 01 != 00 *)
      "MZ";
    ]
  in
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("reject invalid base32 " ^ bad)
        true
        (Totp.base32_decode bad = Error `Invalid_base32))
    invalid

let test_secrets_and_redaction () =
  let s1 = Totp.generate_secret () in
  let s2 = Totp.generate_secret () in
  Alcotest.(check int)
    "default secret is 20 bytes" 20
    (String.length (Totp.secret_to_raw_bytes s1));
  Alcotest.(check int)
    "20-byte base32 secret is 32 chars" 32
    (String.length (Totp.secret_to_base32 s1));
  Alcotest.(check bool)
    "distinct random secrets" false (Totp.secret_equal s1 s2);
  Alcotest.(check string)
    "pp_secret redacts" "<REDACTED>"
    (Format.asprintf "%a" Totp.pp_secret s1);
  let b32 = Totp.secret_to_base32 s1 in
  let spaced =
    String.sub b32 0 4 ^ " " ^ String.sub b32 4 4 ^ "-"
    ^ String.lowercase_ascii (String.sub b32 8 (String.length b32 - 8))
  in
  (match Totp.secret_of_base32 spaced with
  | Ok decoded ->
      Alcotest.(check bool)
        "roundtrip with spaces/hyphens/lowercase" true
        (Totp.secret_equal s1 decoded)
  | Error _ -> Alcotest.fail "Expected spaced base32 secret to decode");
  Alcotest.(check bool)
    "empty base32 rejected" true
    (Totp.secret_of_base32 "  -  " = Error `Empty);
  Alcotest.(check bool)
    "empty raw rejected" true
    (Totp.secret_of_raw_bytes "" = Error `Empty);
  let raised_short =
    try
      ignore (Totp.generate_secret ~bytes_len:15 ());
      false
    with Invalid_argument _ -> true
  in
  Alcotest.(check bool) "bytes_len < 16 raises" true raised_short

let test_rfc6238_vectors () =
  let secret_sha1 =
    Result.get_ok (Totp.secret_of_raw_bytes "12345678901234567890")
  in
  let secret_sha256 =
    Result.get_ok (Totp.secret_of_raw_bytes "12345678901234567890123456789012")
  in
  let secret_sha512 =
    Result.get_ok
      (Totp.secret_of_raw_bytes
         "1234567890123456789012345678901234567890123456789012345678901234")
  in
  let cfg_sha1_8 = { Totp.default_config with algorithm = Sha1; digits = 8 } in
  let cfg_sha256_8 =
    { Totp.default_config with algorithm = Sha256; digits = 8 }
  in
  let cfg_sha512_8 =
    { Totp.default_config with algorithm = Sha512; digits = 8 }
  in
  let vectors =
    [
      (59L, "94287082", "46119246", "90693936", "287082");
      (1_111_111_109L, "07081804", "68084774", "25091201", "081804");
      (1_111_111_111L, "14050471", "67062674", "99943326", "050471");
      (1_234_567_890L, "89005924", "91819424", "93441116", "005924");
      (2_000_000_000L, "69279037", "90698825", "38618901", "279037");
      (20_000_000_000L, "65353130", "77737706", "47863826", "353130");
    ]
  in
  List.iter
    (fun (unix_s, sha1_8, sha256_8, sha512_8, sha1_6) ->
      let now = ptime_of_int64 unix_s in
      let label = Printf.sprintf "t=%Ld" unix_s in
      Alcotest.(check string)
        (label ^ " SHA1 8-digit") sha1_8
        (Totp.generate ~config:cfg_sha1_8 ~secret:secret_sha1 ~now ());
      Alcotest.(check string)
        (label ^ " SHA256 8-digit")
        sha256_8
        (Totp.generate ~config:cfg_sha256_8 ~secret:secret_sha256 ~now ());
      Alcotest.(check string)
        (label ^ " SHA512 8-digit")
        sha512_8
        (Totp.generate ~config:cfg_sha512_8 ~secret:secret_sha512 ~now ());
      Alcotest.(check string)
        (label ^ " SHA1 6-digit default")
        sha1_6
        (Totp.generate ~secret:secret_sha1 ~now ());
      Alcotest.(check bool)
        (label ^ " default verify")
        true
        (Totp.verify ~secret:secret_sha1 ~now sha1_6))
    vectors

let test_drift_window_and_replay_guard () =
  let secret =
    Result.get_ok (Totp.secret_of_raw_bytes "12345678901234567890")
  in
  let t0 = ptime_of_int64 1_234_567_890L in
  let step0 = Totp.step_of_ptime t0 in
  let code_m2 = Totp.generate_for_step ~secret ~step:(Int64.sub step0 2L) () in
  let code_m1 = Totp.generate_for_step ~secret ~step:(Int64.sub step0 1L) () in
  let code_0 = Totp.generate_for_step ~secret ~step:step0 () in
  let code_p1 = Totp.generate_for_step ~secret ~step:(Int64.add step0 1L) () in
  let code_p2 = Totp.generate_for_step ~secret ~step:(Int64.add step0 2L) () in
  (* Default window = 1 accepts -1, 0, +1 and rejects -2, +2 *)
  Alcotest.(check (option int64))
    "step -1 accepted"
    (Some (Int64.sub step0 1L))
    (Totp.verify_at_step ~secret ~now:t0 code_m1);
  Alcotest.(check (option int64))
    "step 0 accepted with space formatting" (Some step0)
    (Totp.verify_at_step ~secret ~now:t0
       (String.sub code_0 0 3 ^ " " ^ String.sub code_0 3 3));
  Alcotest.(check (option int64))
    "step +1 accepted with hyphen formatting"
    (Some (Int64.add step0 1L))
    (Totp.verify_at_step ~secret ~now:t0
       (String.sub code_p1 0 3 ^ "-" ^ String.sub code_p1 3 3));
  Alcotest.(check bool)
    "step -2 rejected under window=1" false
    (Totp.verify ~secret ~now:t0 code_m2);
  Alcotest.(check bool)
    "step +2 rejected under window=1" false
    (Totp.verify ~secret ~now:t0 code_p2);

  (* Strict window = 0 rejects -1 and +1 *)
  let strict_cfg = { Totp.default_config with window = 0 } in
  Alcotest.(check bool)
    "window=0 accepts exact step" true
    (Totp.verify ~config:strict_cfg ~secret ~now:t0 code_0);
  Alcotest.(check bool)
    "window=0 rejects step -1" false
    (Totp.verify ~config:strict_cfg ~secret ~now:t0 code_m1);
  Alcotest.(check bool)
    "window=0 rejects step +1" false
    (Totp.verify ~config:strict_cfg ~secret ~now:t0 code_p1);

  (* Wider window = 2 accepts -2 and +2 *)
  let wide_cfg = { Totp.default_config with window = 2 } in
  Alcotest.(check bool)
    "window=2 accepts step -2" true
    (Totp.verify ~config:wide_cfg ~secret ~now:t0 code_m2);
  Alcotest.(check bool)
    "window=2 accepts step +2" true
    (Totp.verify ~config:wide_cfg ~secret ~now:t0 code_p2);

  (* Replay guard with last_used_step *)
  Alcotest.(check (option int64))
    "same step replay rejected" None
    (Totp.verify_at_step ~last_used_step:step0 ~secret ~now:t0 code_0);
  Alcotest.(check (option int64))
    "earlier step replay rejected" None
    (Totp.verify_at_step ~last_used_step:step0 ~secret ~now:t0 code_m1);
  Alcotest.(check (option int64))
    "strictly newer step accepted"
    (Some (Int64.add step0 1L))
    (Totp.verify_at_step ~last_used_step:step0 ~secret ~now:t0 code_p1);

  (* Malformed codes rejected *)
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("reject bad code " ^ bad) false
        (Totp.verify ~secret ~now:t0 bad))
    [ ""; "12345"; "1234567"; "abcdef"; "12345a" ]

let test_otpauth_uri () =
  let secret = Result.get_ok (Totp.secret_of_base32 "JBSWY3DPEHPK3PXP") in
  let uri =
    Totp.otpauth_uri ~issuer:"Hash Browns" ~account:"ada+gift@example.com"
      ~secret ()
  in
  Alcotest.(check string)
    "percent-encoded otpauth URI"
    "otpauth://totp/Hash%20Browns:ada%2Bgift%40example.com?secret=JBSWY3DPEHPK3PXP&issuer=Hash%20Browns&algorithm=SHA1&digits=6&period=30"
    uri;
  let custom_cfg =
    { Totp.algorithm = Sha256; digits = 8; period_s = 60; window = 1 }
  in
  let uri2 =
    Totp.otpauth_uri ~config:custom_cfg ~issuer:"Acme" ~account:"bob@acme.test"
      ~secret ()
  in
  Alcotest.(check string)
    "custom algorithm/digits/period URI"
    "otpauth://totp/Acme:bob%40acme.test?secret=JBSWY3DPEHPK3PXP&issuer=Acme&algorithm=SHA256&digits=8&period=60"
    uri2;
  List.iter
    (fun (issuer, account) ->
      let raised =
        try
          ignore (Totp.otpauth_uri ~issuer ~account ~secret ());
          false
        with Invalid_argument _ -> true
      in
      Alcotest.(check bool)
        (Printf.sprintf "invalid (%S, %S) raises" issuer account)
        true raised)
    [
      ("", "ada@example.com");
      ("Bad:Issuer", "ada@example.com");
      ("Acme\n", "ada@example.com");
      ("Acme", "   ");
      ("Acme", "ada\r@example.com");
    ]

let test_recovery_codes () =
  let pairs = Totp.generate_recovery_codes () in
  Alcotest.(check int) "default generates 8 codes" 8 (List.length pairs);
  let raw_codes = List.map (fun (c, _) -> Totp.expose_recovery_code c) pairs in
  let hashes = List.map snd pairs in
  (* All codes unique and formatted XXXX-XXXX-XXXX-XXXX (19 chars) *)
  List.iter
    (fun (code, h) ->
      let raw = Totp.expose_recovery_code code in
      Alcotest.(check int) "formatted length 19" 19 (String.length raw);
      Alcotest.(check string)
        "pp_recovery_code redacts" "<REDACTED>"
        (Format.asprintf "%a" Totp.pp_recovery_code code);
      let hs = Totp.recovery_code_hash_to_string h in
      Alcotest.(check int) "SHA-256 hex digest length 64" 64 (String.length hs);
      Alcotest.(check bool)
        "recovery_code_hash_of_string validates digest" true
        (Result.is_ok (Totp.recovery_code_hash_of_string hs)))
    pairs;
  let unique_codes = List.sort_uniq String.compare raw_codes in
  Alcotest.(check int) "all 8 codes unique" 8 (List.length unique_codes);

  (* Hash validation rejects invalid digests *)
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("reject bad hash " ^ bad) true
        (Totp.recovery_code_hash_of_string bad = Error `Invalid_hash))
    [ ""; "abc"; String.make 64 'G'; String.make 64 'A' ];

  (* Verification normalizes case, spaces, and hyphens *)
  let first_raw = List.hd raw_codes in
  let mangled =
    "  "
    ^ String.lowercase_ascii
        (String.concat " " (String.split_on_char '-' first_raw))
    ^ "\n"
  in
  Alcotest.(check bool)
    "verify_recovery_code matches normalized code" true
    (Totp.verify_recovery_code ~stored_hashes:hashes mangled);
  Alcotest.(check bool)
    "verify_recovery_code rejects empty" false
    (Totp.verify_recovery_code ~stored_hashes:hashes "  ---  ");
  Alcotest.(check bool)
    "verify_recovery_code rejects wrong code" false
    (Totp.verify_recovery_code ~stored_hashes:hashes "AAAA-BBBB-CCCC-DDDD");

  (* Consumption removes matched digest and blocks replay *)
  let remaining =
    match Totp.consume_recovery_code ~stored_hashes:hashes mangled with
    | `Matched rem -> rem
    | `Invalid -> Alcotest.fail "Expected recovery code consumption to match"
  in
  Alcotest.(check int) "7 hashes remain" 7 (List.length remaining);
  Alcotest.(check bool)
    "replaying consumed code returns Invalid" true
    (Totp.consume_recovery_code ~stored_hashes:remaining first_raw = `Invalid);
  (* Other unconsumed codes still work *)
  let second_raw = List.nth raw_codes 1 in
  match Totp.consume_recovery_code ~stored_hashes:remaining second_raw with
  | `Matched rem2 ->
      Alcotest.(check int)
        "6 hashes remain after 2nd consume" 6 (List.length rem2)
  | `Invalid -> Alcotest.fail "Expected second recovery code to remain valid"

let () =
  Alcotest.run "test_auth_totp"
    [
      ( "Base32_and_secrets",
        [
          Alcotest.test_case "RFC 4648 Base32 encode/decode and strict errors"
            `Quick test_base32_rfc4648;
          Alcotest.test_case "secret generation, roundtrip, and redaction"
            `Quick test_secrets_and_redaction;
        ] );
      ( "RFC6238_TOTP",
        [
          Alcotest.test_case
            "RFC 6238 Appendix B test vectors (SHA1/256/512 + 6-digit default)"
            `Quick test_rfc6238_vectors;
          Alcotest.test_case
            "configurable +-1 step drift window and replay guard" `Quick
            test_drift_window_and_replay_guard;
          Alcotest.test_case "otpauth:// URI formatting and validation" `Quick
            test_otpauth_uri;
        ] );
      ( "Recovery_codes",
        [
          Alcotest.test_case
            "SHA-256 recovery code generation, normalization, and consumption"
            `Quick test_recovery_codes;
        ] );
    ]
