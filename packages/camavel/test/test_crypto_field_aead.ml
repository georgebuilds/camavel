module Field_aead = Camavel.Crypto.Field_aead
module Secret = Camavel.Secret

let make_key byte_char =
  match Secret.of_raw_bytes (String.make 32 byte_char) with
  | Ok k -> k
  | Error err -> Alcotest.fail (Secret.decode_error_to_string err)

let test_roundtrip_and_fresh_nonces () =
  let app_key = make_key 'a' in
  let cipher =
    Field_aead.create ~app_key ~purpose:"users.two_factor_secret" ()
  in
  Alcotest.(check string)
    "purpose accessor" "users.two_factor_secret"
    (Field_aead.purpose cipher);
  Alcotest.(check string)
    "pp redacts cipher" "<REDACTED>"
    (Format.asprintf "%a" Field_aead.pp cipher);
  let samples =
    [
      "";
      "JBSWY3DPEHPK3PXP";
      "caf\xc3\xa9-secret-\xf0\x9f\x90\xaa";
      String.init 4096 (fun i -> Char.chr (i mod 256));
    ]
  in
  List.iter
    (fun pt ->
      let ct1 = Field_aead.encrypt cipher pt in
      let ct2 = Field_aead.encrypt cipher pt in
      Alcotest.(check bool)
        "versioned v1 prefix" true
        (String.starts_with ~prefix:"v1." ct1);
      Alcotest.(check bool)
        "fresh CSPRNG nonce produces distinct ciphertexts" true
        (not (String.equal ct1 ct2));
      Alcotest.(check (result string string))
        "decrypt ct1" (Ok pt)
        (Field_aead.decrypt cipher ct1
        |> Result.map_error Field_aead.error_to_string);
      Alcotest.(check (result string string))
        "decrypt ct2" (Ok pt)
        (Field_aead.decrypt cipher ct2
        |> Result.map_error Field_aead.error_to_string);
      match Field_aead.decrypt_with_info cipher ct1 with
      | Ok info ->
          Alcotest.(check string)
            "decrypt_with_info plaintext" pt info.plaintext;
          Alcotest.(check bool)
            "primary key sets decrypted_with_previous_key=false" false
            info.decrypted_with_previous_key
      | Error err -> Alcotest.fail (Field_aead.error_to_string err))
    samples

let test_purpose_and_aad_separation () =
  let app_key = make_key 'b' in
  let totp_cipher =
    Field_aead.create ~app_key ~purpose:"users.two_factor_secret" ()
  in
  let recovery_cipher =
    Field_aead.create ~app_key ~purpose:"users.two_factor_recovery_codes" ()
  in
  let ct = Field_aead.encrypt totp_cipher ~aad:"user-1" "JBSWY3DPEHPK3PXP" in
  Alcotest.(check (result string string))
    "matching purpose and aad decrypts" (Ok "JBSWY3DPEHPK3PXP")
    (Field_aead.decrypt totp_cipher ~aad:"user-1" ct
    |> Result.map_error Field_aead.error_to_string);
  Alcotest.(check bool)
    "different purpose rejected" true
    (match Field_aead.decrypt recovery_cipher ~aad:"user-1" ct with
    | Error `Decryption_failed -> true
    | _ -> false);
  Alcotest.(check bool)
    "different aad (row transplant) rejected" true
    (match Field_aead.decrypt totp_cipher ~aad:"user-2" ct with
    | Error `Decryption_failed -> true
    | _ -> false);
  Alcotest.(check bool)
    "missing aad rejected" true
    (match Field_aead.decrypt totp_cipher ct with
    | Error `Decryption_failed -> true
    | _ -> false);
  (* Ensure purpose/aad delimiter ambiguity is impossible *)
  let c1 = Field_aead.create ~app_key ~purpose:"a:b" () in
  let c2 = Field_aead.create ~app_key ~purpose:"a" () in
  let ct_ambig = Field_aead.encrypt c1 ~aad:"c" "secret" in
  Alcotest.(check bool)
    "length-prefixed purpose prevents a:b+c == a+b:c collision" true
    (match Field_aead.decrypt c2 ~aad:"b:c" ct_ambig with
    | Error `Decryption_failed -> true
    | _ -> false)

let test_key_rotation_previous_keys () =
  let key_v1 = make_key '1' in
  let key_v2 = make_key '2' in
  let key_v3 = make_key '3' in
  let purpose = "users.two_factor_secret" in
  let c_v1 = Field_aead.create ~app_key:key_v1 ~purpose () in
  let c_v2 =
    Field_aead.create ~app_key:key_v2 ~previous_keys:[ key_v1 ] ~purpose ()
  in
  let c_v3 =
    Field_aead.create ~app_key:key_v3 ~previous_keys:[ key_v2; key_v1 ] ~purpose
      ()
  in
  let c_v3_only = Field_aead.create ~app_key:key_v3 ~purpose () in

  let ct_from_v1 = Field_aead.encrypt c_v1 ~aad:"u-42" "SECRET-V1" in
  let ct_from_v2 = Field_aead.encrypt c_v2 ~aad:"u-42" "SECRET-V2" in
  let ct_from_v3 = Field_aead.encrypt c_v3 ~aad:"u-42" "SECRET-V3" in

  (* v3 cipher decrypts v3 (primary), v2 (previous #1), and v1 (previous #2) *)
  (match Field_aead.decrypt_with_info c_v3 ~aad:"u-42" ct_from_v3 with
  | Ok { plaintext; decrypted_with_previous_key } ->
      Alcotest.(check string) "v3 plaintext" "SECRET-V3" plaintext;
      Alcotest.(check bool) "v3 used primary" false decrypted_with_previous_key
  | Error err -> Alcotest.fail (Field_aead.error_to_string err));
  (match Field_aead.decrypt_with_info c_v3 ~aad:"u-42" ct_from_v2 with
  | Ok { plaintext; decrypted_with_previous_key } ->
      Alcotest.(check string) "v2 plaintext" "SECRET-V2" plaintext;
      Alcotest.(check bool) "v2 used previous" true decrypted_with_previous_key
  | Error err -> Alcotest.fail (Field_aead.error_to_string err));
  (match Field_aead.decrypt_with_info c_v3 ~aad:"u-42" ct_from_v1 with
  | Ok { plaintext; decrypted_with_previous_key } ->
      Alcotest.(check string) "v1 plaintext" "SECRET-V1" plaintext;
      Alcotest.(check bool) "v1 used previous" true decrypted_with_previous_key
  | Error err -> Alcotest.fail (Field_aead.error_to_string err));

  (* Once previous keys are retired, old ciphertexts fail cleanly *)
  Alcotest.(check bool)
    "retired v1 key rejected" true
    (match Field_aead.decrypt c_v3_only ~aad:"u-42" ct_from_v1 with
    | Error `Decryption_failed -> true
    | _ -> false);
  Alcotest.(check bool)
    "retired v2 key rejected" true
    (match Field_aead.decrypt c_v3_only ~aad:"u-42" ct_from_v2 with
    | Error `Decryption_failed -> true
    | _ -> false);
  Alcotest.(check (result string string))
    "primary v3 still decrypts" (Ok "SECRET-V3")
    (Field_aead.decrypt c_v3_only ~aad:"u-42" ct_from_v3
    |> Result.map_error Field_aead.error_to_string)

let flip_byte_in_token token idx =
  let b64 = String.sub token 3 (String.length token - 3) in
  let raw =
    Result.get_ok
      (Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet b64)
  in
  let buf = Bytes.of_string raw in
  let prev = Char.code (Bytes.get buf idx) in
  Bytes.set buf idx (Char.chr (prev lxor 0x01));
  "v1."
  ^ Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
      (Bytes.unsafe_to_string buf)

let test_tamper_and_malformed_rejection () =
  let app_key = make_key 'x' in
  let cipher = Field_aead.create ~app_key ~purpose:"users.totp" () in
  let ct = Field_aead.encrypt cipher "my-sensitive-column" in
  let raw_len =
    let b64 = String.sub ct 3 (String.length ct - 3) in
    String.length
      (Result.get_ok
         (Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet b64))
  in
  (* Flip bit in nonce, ciphertext body, and Poly1305 tag *)
  List.iter
    (fun idx ->
      let tampered = flip_byte_in_token ct idx in
      Alcotest.(check bool)
        (Printf.sprintf "tampered byte at %d rejected" idx)
        true
        (match Field_aead.decrypt cipher tampered with
        | Error `Decryption_failed -> true
        | _ -> false))
    [ 0; 11; 12; raw_len - 1 ];
  (* Malformed tokens *)
  let malformed_cases =
    [
      "";
      "v2." ^ String.sub ct 3 (String.length ct - 3);
      "v1.";
      "v1.not valid base64!!";
      ct ^ "=";
      "v1."
      ^ Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
          (String.make 27 'z');
    ]
  in
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        (Printf.sprintf "malformed %S rejected" bad)
        true
        (match Field_aead.decrypt cipher bad with
        | Error `Malformed -> true
        | _ -> false))
    malformed_cases

let test_invalid_purpose () =
  let app_key = make_key 'p' in
  List.iter
    (fun bad_purpose ->
      let raised =
        try
          ignore (Field_aead.create ~app_key ~purpose:bad_purpose ());
          false
        with Invalid_argument _ -> true
      in
      Alcotest.(check bool)
        (Printf.sprintf "invalid purpose %S raises" bad_purpose)
        true raised)
    [ ""; "   "; "users\x00totp" ]

let () =
  Alcotest.run "test_crypto_field_aead"
    [
      ( "Field_aead",
        [
          Alcotest.test_case "roundtrip, redaction, and fresh CSPRNG nonces"
            `Quick test_roundtrip_and_fresh_nonces;
          Alcotest.test_case "HKDF purpose separation and AAD row binding"
            `Quick test_purpose_and_aad_separation;
          Alcotest.test_case "key rotation fallback via previous_keys" `Quick
            test_key_rotation_previous_keys;
          Alcotest.test_case "tamper detection and malformed token rejection"
            `Quick test_tamper_and_malformed_rejection;
          Alcotest.test_case "invalid purpose raises Invalid_argument" `Quick
            test_invalid_purpose;
        ] );
    ]
