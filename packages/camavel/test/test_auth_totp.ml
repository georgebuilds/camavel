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

module Enrolment = Totp.Enrolment

let storage_error =
  Alcotest.testable Enrolment.pp_storage_error
    (fun (a : Enrolment.storage_error) b -> a = b)

let enrolment =
  Alcotest.testable Enrolment.pp (fun a b ->
      Enrolment.to_storage a = Enrolment.to_storage b)

let of_storage stored =
  match Enrolment.of_storage stored with
  | Ok t -> t
  | Error err -> Alcotest.fail (Enrolment.storage_error_to_string err)

let rfc_secret length =
  Result.get_ok
    (Totp.secret_of_raw_bytes
       (String.init length (fun i -> "1234567890".[i mod 10])))

let sha1_secret = rfc_secret 20
let b32 = "GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ"

let test_legacy_config_is_frozen () =
  let frozen =
    { Totp.algorithm = Sha1; digits = 6; period_s = 30; window = 1 }
  in
  Alcotest.(check bool) "legacy_config" true (Totp.legacy_config = frozen);
  Alcotest.(check bool) "default_config" true (Totp.default_config = frozen);
  Alcotest.(check string)
    "a new enrolment uses SHA-1" ("v1:SHA1:6:30:" ^ b32)
    (Enrolment.to_storage (Enrolment.create sha1_secret))

let test_enrolment_rfc6238_vectors () =
  List.iter
    (fun (algorithm, length, codes) ->
      let recorded =
        Enrolment.create ~algorithm ~digits:8 (rfc_secret length)
        |> Enrolment.to_storage |> of_storage
      in
      List.iter2
        (fun unix_s code ->
          let now = ptime_of_int64 unix_s in
          let step = Some (Int64.div unix_s 30L) in
          let label =
            Printf.sprintf "%s t=%Ld"
              (Totp.algorithm_to_string algorithm)
              unix_s
          in
          Alcotest.(check (option int64))
            label step
            (Enrolment.verify_at_step ~now recorded code);
          Alcotest.(check (option (pair enrolment int64)))
            (label ^ " confirmed")
            (Option.map (fun step -> (recorded, step)) step)
            (Enrolment.confirm ~now recorded code))
        [
          59L;
          1_111_111_109L;
          1_111_111_111L;
          1_234_567_890L;
          2_000_000_000L;
          20_000_000_000L;
        ]
        codes)
    [
      ( Totp.Sha1,
        20,
        [
          "94287082"; "07081804"; "14050471"; "89005924"; "69279037"; "65353130";
        ] );
      ( Sha256,
        32,
        [
          "46119246"; "68084774"; "67062674"; "91819424"; "90698825"; "77737706";
        ] );
      ( Sha512,
        64,
        [
          "90693936"; "25091201"; "99943326"; "93441116"; "38618901"; "47863826";
        ] );
    ]

let test_enrolment_storage () =
  List.iter
    (fun (algorithm, digits, period_s, expected) ->
      let t = Enrolment.create ~algorithm ~digits ~period_s sha1_secret in
      let stored = Enrolment.to_storage t in
      Alcotest.(check string) "stored form" (expected ^ b32) stored;
      let read = of_storage stored in
      Alcotest.(check bool)
        (expected ^ " round trip") true
        (Enrolment.algorithm read = algorithm
        && Enrolment.digits read = digits
        && Enrolment.period_s read = period_s
        && Totp.secret_equal (Enrolment.secret read) sha1_secret))
    [
      (Totp.Sha1, 6, 30, "v1:SHA1:6:30:");
      (Sha256, 8, 60, "v1:SHA256:8:60:");
      (Sha512, 7, 1, "v1:SHA512:7:1:");
      (Sha1, 6, 3600, "v1:SHA1:6:3600:");
    ];
  List.iter
    (fun stored ->
      Alcotest.check enrolment "a secret alone reads as the legacy enrolment"
        (Enrolment.create ~algorithm:Sha1 ~digits:6 ~period_s:30 sha1_secret)
        (of_storage stored))
    [
      b32;
      String.lowercase_ascii b32;
      "GEZD GNBV GY3T QOJQ GEZD GNBV GY3T QOJQ";
      "GEZDGNBV-GY3TQOJQ-GEZDGNBV-GY3TQOJQ";
    ];
  List.iter
    (fun (stored, expected) ->
      match Enrolment.of_storage stored with
      | Ok _ -> Alcotest.fail ("accepted " ^ stored)
      | Error err ->
          Alcotest.check storage_error stored expected err;
          let contains_secret message =
            let n = String.length "GEZD" in
            List.exists
              (fun i -> String.sub message i n = "GEZD")
              (List.init (max 0 (String.length message - n + 1)) Fun.id)
          in
          Alcotest.(check bool)
            "the error does not contain the secret" false
            (contains_secret (Enrolment.storage_error_to_string err)))
    [
      ("", `Malformed);
      (" - ", `Malformed);
      ("0189", `Malformed);
      (b32 ^ ":", `Malformed);
      (":" ^ b32, `Malformed);
      ("otpauth://totp/Acme:ada?secret=" ^ b32, `Malformed);
      ("v1", `Malformed);
      ("v1:" ^ b32, `Malformed);
      ("v1:SHA1:6:30:", `Malformed);
      ("v1:SHA1:6:30:0189", `Malformed);
      ("v1:SHA1:6:30:" ^ b32 ^ ":", `Malformed);
      ("v1:SHA1:6:30:" ^ b32 ^ "\n", `Malformed);
      ("v1:SHA1:6:30:" ^ String.lowercase_ascii b32, `Malformed);
      ("v1:SHA1:06:30:" ^ b32, `Malformed);
      ("v1:SHA1:0x6:30:" ^ b32, `Malformed);
      ("v1:SHA1:6:3_0:" ^ b32, `Malformed);
      ("v1:SHA1:6: 30:" ^ b32, `Malformed);
      ("v1:SHA1:six:30:" ^ b32, `Malformed);
      ("v1:SHA1::30:" ^ b32, `Malformed);
      ("V1:SHA1:6:30:" ^ b32, `Malformed);
      ("v:SHA1:6:30:" ^ b32, `Malformed);
      ("v2:SHA1:6:30:" ^ b32, `Unknown_version);
      ("v10:" ^ b32, `Unknown_version);
      ("v1:MD5:6:30:" ^ b32, `Unsupported_algorithm);
      ("v1:sha1:6:30:" ^ b32, `Unsupported_algorithm);
      ("v1:SHA1:5:30:" ^ b32, `Out_of_range);
      ("v1:SHA1:9:30:" ^ b32, `Out_of_range);
      ("v1:SHA1:-6:30:" ^ b32, `Out_of_range);
      ("v1:SHA1:6:0:" ^ b32, `Out_of_range);
      ("v1:SHA1:6:3601:" ^ b32, `Out_of_range);
    ];
  Alcotest.(check string)
    "pp redacts the secret"
    "<TOTP enrolment SHA256, 6 digits, 30 s, secret REDACTED>"
    (Format.asprintf "%a" Enrolment.pp
       (Enrolment.create ~algorithm:Sha256 sha1_secret));
  List.iter
    (fun (digits, period_s) ->
      match Enrolment.create ~digits ~period_s sha1_secret with
      | _ -> Alcotest.fail "create accepted an out-of-range value"
      | exception Invalid_argument _ -> ())
    [ (5, 30); (9, 30); (6, 0); (6, 3601) ]

let now = ptime_of_int64 1_234_567_890L
let step = Totp.step_of_ptime now

let code algorithm offset =
  Totp.generate_for_step
    ~config:{ Totp.default_config with algorithm }
    ~secret:sha1_secret
    ~step:(Int64.add step (Int64.of_int offset))
    ()

let confirmed ?window ?(now = now) offered code =
  Option.map
    (fun (t, step) -> (Enrolment.algorithm t, step))
    (Enrolment.confirm ?window ~now offered code)

let test_enrolment_confirmation () =
  let check label expected actual =
    Alcotest.(check bool) label true (expected = actual)
  in
  let offered = Enrolment.create ~algorithm:Sha256 sha1_secret in
  Alcotest.(check string)
    "the QR code offers SHA-256"
    ("otpauth://totp/Acme:ada?secret=" ^ b32
   ^ "&issuer=Acme&algorithm=SHA256&digits=6&period=30")
    (Enrolment.otpauth_uri ~issuer:"Acme" ~account:"ada" offered);
  check "an app that uses SHA-256"
    (Some (Totp.Sha256, step))
    (confirmed offered (code Sha256 0));
  check "an app that ignores the algorithm"
    (Some (Totp.Sha1, step))
    (confirmed offered (code Sha1 0));
  check "SHA-1 in the previous step"
    (Some (Totp.Sha1, Int64.pred step))
    (confirmed offered (code Sha1 (-1)));
  check "outside the window" None (confirmed offered (code Sha1 2));
  check "a wider window"
    (Some (Totp.Sha1, Int64.add step 2L))
    (confirmed ~window:2 offered (code Sha1 2));
  check "another algorithm" None (confirmed offered (code Sha512 0));
  check "malformed code" None (confirmed offered "12345");
  let sha1_offer = Enrolment.create sha1_secret in
  check "SHA-1 offer"
    (Some (Totp.Sha1, step))
    (confirmed sha1_offer (code Sha1 0));
  check "a SHA-1 offer does not accept SHA-256" None
    (confirmed sha1_offer (code Sha256 0));
  (* Both algorithms give this code for this secret in this time step. *)
  let step = 1759331L and ambiguous = "958889" in
  List.iter
    (fun algorithm ->
      Alcotest.(check string)
        "ambiguous code" ambiguous
        (Totp.generate_for_step
           ~config:{ Totp.default_config with algorithm }
           ~secret:sha1_secret ~step ()))
    [ Totp.Sha1; Sha256 ];
  check "a code that fits both algorithms is refused" None
    (confirmed ~window:0
       ~now:(ptime_of_int64 (Int64.mul step 30L))
       offered ambiguous)

(* Real codes of this secret that are the same in the first and the last step of
   a window. *)
let test_repeated_code () =
  List.iter
    (fun (algorithm, step, code) ->
      let name = Totp.algorithm_to_string algorithm in
      let config = { Totp.default_config with algorithm } in
      let now = ptime_of_int64 (Int64.mul step 30L) in
      let latest = Int64.succ step in
      List.iter
        (fun step ->
          Alcotest.(check string)
            (name ^ ": the code repeats")
            code
            (Totp.generate_for_step ~config ~secret:sha1_secret ~step ()))
        [ Int64.pred step; latest ];
      let check label = Alcotest.(check (option int64)) (name ^ ": " ^ label) in
      check "the shared verifier" (Some latest)
        (Totp.verify_at_step ~config ~secret:sha1_secret ~now code);
      let recorded, used =
        Option.get
          (Enrolment.confirm ~now
             (Enrolment.create ~algorithm:Sha256 sha1_secret)
             code)
      in
      Alcotest.(check bool)
        (name ^ " is recorded") true
        (Enrolment.algorithm recorded = algorithm);
      check "confirmation" (Some latest) (Some used);
      check "the code cannot be used again" None
        (Enrolment.verify_at_step ~last_used_step:used ~now recorded code);
      check "a repeat after an earlier use" (Some latest)
        (Enrolment.verify_at_step ~last_used_step:(Int64.pred step) ~now
           recorded code))
    [ (Totp.Sha1, 153_568L, "468457"); (Sha256, 172_320L, "387387") ]

let test_enrolment_sign_in () =
  let verify ?window ?last_used_step t code =
    Enrolment.verify_at_step ?window ?last_used_step ~now t code
  in
  let check = Alcotest.(check (option int64)) in
  let offered = Enrolment.create ~algorithm:Sha256 sha1_secret in
  List.iter
    (fun (used, other) ->
      let recorded, used_step =
        Option.get (Enrolment.confirm ~now offered (code used 0))
      in
      let recorded = of_storage (Enrolment.to_storage recorded) in
      check "the recorded algorithm" (Some step) (verify recorded (code used 0));
      check "the other algorithm" None (verify recorded (code other 0));
      check "the confirmation code cannot be used again" None
        (verify ~last_used_step:used_step recorded (code used 0));
      check "an earlier code" None
        (verify ~last_used_step:used_step recorded (code used (-1)));
      check "the next code"
        (Some (Int64.succ step))
        (verify ~last_used_step:used_step recorded (code used 1)))
    [ (Totp.Sha256, Totp.Sha1); (Sha1, Sha256) ];
  let legacy = of_storage b32 in
  List.iter
    (fun offset ->
      let code = code Sha1 offset in
      let label = Printf.sprintf "a stored secret, offset %d" offset in
      check label
        (Totp.verify_at_step ~secret:sha1_secret ~now code)
        (verify legacy code);
      check (label ^ ", window 1")
        (if abs offset <= 1 then Some (Int64.add step (Int64.of_int offset))
         else None)
        (verify legacy code))
    [ -2; -1; 0; 1; 2 ];
  check "window 0" None (verify ~window:0 legacy (code Sha1 1));
  check "window 2"
    (Some (Int64.add step 2L))
    (verify ~window:2 legacy (code Sha1 2));
  let slow = Enrolment.create ~digits:8 ~period_s:60 sha1_secret in
  let slow_code =
    Totp.generate
      ~config:{ Totp.default_config with digits = 8; period_s = 60 }
      ~secret:sha1_secret ~now ()
  in
  check "the recorded digits and period"
    (Some (Int64.div 1_234_567_890L 60L))
    (verify (of_storage (Enrolment.to_storage slow)) slow_code)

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
      ( "Enrolment",
        [
          Alcotest.test_case "the legacy configuration is frozen" `Quick
            test_legacy_config_is_frozen;
          Alcotest.test_case "RFC 6238 vectors for each recorded algorithm"
            `Quick test_enrolment_rfc6238_vectors;
          Alcotest.test_case "storage format, stored secrets, and errors" `Quick
            test_enrolment_storage;
          Alcotest.test_case "confirmation records the proven algorithm" `Quick
            test_enrolment_confirmation;
          Alcotest.test_case "a code that repeats within the window" `Quick
            test_repeated_code;
          Alcotest.test_case "sign-in, replay protection, and window" `Quick
            test_enrolment_sign_in;
        ] );
      ( "Recovery_codes",
        [
          Alcotest.test_case
            "SHA-256 recovery code generation, normalization, and consumption"
            `Quick test_recovery_codes;
        ] );
    ]
