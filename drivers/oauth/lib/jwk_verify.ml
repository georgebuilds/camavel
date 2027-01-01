(* MIT License. Pure-OCaml RS256/ES256/ES384/EdDSA JWKS and OIDC ID-token verifier. *)

type alg = RS256 | ES256 | ES384 | EdDSA

type jwk = {
  kid : string option;
  alg : alg option;
  key :
    [ `Rsa of Mirage_crypto_pk.Rsa.pub
    | `P256 of Mirage_crypto_ec.P256.Dsa.pub
    | `P384 of Mirage_crypto_ec.P384.Dsa.pub
    | `Ed25519 of Mirage_crypto_ec.Ed25519.pub ];
}

type jwks = jwk list

type verified_claims = {
  iss : string;
  sub : string;
  aud : string list;
  exp : float;
  iat : float option;
  nonce : string option;
  email : string option;
  email_verified : bool;
  name : string option;
  picture : string option;
  raw : Yojson.Safe.t;
}

type verify_error =
  | Malformed_jwt of string
  | Forbidden_algorithm of string
  | Unknown_kid of string option
  | Invalid_signature
  | Issuer_mismatch of { expected : string; actual : string }
  | Audience_mismatch of { expected : string; actual : string list }
  | Azp_mismatch of { expected : string; actual : string option }
  | Token_expired of { exp : float; now : float }
  | Token_not_yet_valid of { nbf : float; now : float }
  | Nonce_mismatch
  | Missing_claim of string

let pp_verify_error fmt = function
  | Malformed_jwt msg -> Format.fprintf fmt "Malformed JWT: %s" msg
  | Forbidden_algorithm alg ->
      Format.fprintf fmt "Forbidden JWT algorithm %S" alg
  | Unknown_kid None ->
      Format.pp_print_string fmt "No matching JWK found in JWKS"
  | Unknown_kid (Some k) -> Format.fprintf fmt "Unknown JWK kid %S" k
  | Invalid_signature -> Format.pp_print_string fmt "Invalid JWT signature"
  | Issuer_mismatch { expected; actual } ->
      Format.fprintf fmt "JWT issuer mismatch: expected %S, got %S" expected
        actual
  | Audience_mismatch { expected; actual } ->
      Format.fprintf fmt "JWT audience mismatch: expected %S, got [%s]" expected
        (String.concat ", " actual)
  | Azp_mismatch { expected; actual } ->
      Format.fprintf fmt "JWT azp mismatch: expected %S, got %s" expected
        (Option.value ~default:"<missing>" actual)
  | Token_expired { exp; now } ->
      Format.fprintf fmt "JWT expired (exp=%.0f, now=%.0f)" exp now
  | Token_not_yet_valid { nbf; now } ->
      Format.fprintf fmt "JWT not yet valid (nbf=%.0f, now=%.0f)" nbf now
  | Nonce_mismatch -> Format.pp_print_string fmt "JWT nonce mismatch"
  | Missing_claim c -> Format.fprintf fmt "JWT missing required claim %S" c

let b64url_decode s =
  match Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet s with
  | Ok raw -> Ok raw
  | Error (`Msg msg) -> Error msg

let z_of_big_endian_bytes s =
  let len = String.length s in
  let rec loop acc i =
    if i >= len then acc
    else
      let next = Z.(add (shift_left acc 8) (of_int (Char.code s.[i]))) in
      loop next (i + 1)
  in
  loop Z.zero 0

let pad_left ~size s =
  let len = String.length s in
  if len = size then Ok s
  else if len > size then
    Error (Printf.sprintf "EC coordinate exceeds %d bytes" size)
  else Ok (String.make (size - len) '\x00' ^ s)

let alg_of_string = function
  | "RS256" -> Some RS256
  | "ES256" -> Some ES256
  | "ES384" -> Some ES384
  | "EdDSA" -> Some EdDSA
  | _ -> None

let assoc_string fields key =
  match List.assoc_opt key fields with Some (`String s) -> Some s | _ -> None

(* An unusable P-384 key is skipped, as RFC 7517 section 5 recommends, so that it
   cannot make the other keys of a provider unavailable. *)
let parse_p384 fields =
  let coordinate name =
    match Option.map b64url_decode (assoc_string fields name) with
    | Some (Ok raw) -> Result.to_option (pad_left ~size:48 raw)
    | Some (Error _) | None -> None
  in
  match (coordinate "x", coordinate "y") with
  | Some x, Some y ->
      Result.to_option
        (Mirage_crypto_ec.P384.Dsa.pub_of_octets ("\x04" ^ x ^ y))
  | _ -> None

let parse_single_jwk = function
  | `Assoc fields -> (
      let use_ok =
        match List.assoc_opt "use" fields with
        | None -> true
        | Some (`String "sig") -> true
        | Some _ -> false
      in
      if not use_ok then Ok None
      else
        let alg_res =
          match List.assoc_opt "alg" fields with
          | None -> Ok None
          | Some (`String raw_alg) -> (
              match alg_of_string raw_alg with
              | Some a -> Ok (Some a)
              | None -> Error `Unsupported_alg)
          | Some _ -> Error `Unsupported_alg
        in
        let is_p384 =
          assoc_string fields "kty" = Some "EC"
          && assoc_string fields "crv" = Some "P-384"
        in
        match alg_res with
        | Error `Unsupported_alg -> Ok None
        (* ES384 and P-384 belong together (RFC 7518 section 3.4). *)
        | Ok (Some ES384) when not is_p384 -> Ok None
        | Ok (Some (RS256 | ES256 | EdDSA)) when is_p384 -> Ok None
        | Ok alg -> (
            let kid = assoc_string fields "kid" in
            match assoc_string fields "kty" with
            | Some "RSA" -> (
                match (assoc_string fields "n", assoc_string fields "e") with
                | Some n_b64, Some e_b64 -> (
                    match (b64url_decode n_b64, b64url_decode e_b64) with
                    | Ok n_raw, Ok e_raw -> (
                        let n = z_of_big_endian_bytes n_raw in
                        let e = z_of_big_endian_bytes e_raw in
                        match Mirage_crypto_pk.Rsa.pub ~e ~n with
                        | Ok pub -> Ok (Some { kid; alg; key = `Rsa pub })
                        | Error (`Msg msg) -> Error ("Invalid RSA JWK: " ^ msg))
                    | Error msg, _ | _, Error msg ->
                        Error ("Invalid RSA base64url: " ^ msg))
                | _ -> Error "RSA JWK missing n or e")
            | Some "EC" -> (
                match assoc_string fields "crv" with
                | Some "P-256" -> (
                    match
                      (assoc_string fields "x", assoc_string fields "y")
                    with
                    | Some x_b64, Some y_b64 -> (
                        match (b64url_decode x_b64, b64url_decode y_b64) with
                        | Ok x_raw, Ok y_raw -> (
                            match
                              (pad_left ~size:32 x_raw, pad_left ~size:32 y_raw)
                            with
                            | Ok x32, Ok y32 -> (
                                let sec1 = "\x04" ^ x32 ^ y32 in
                                match
                                  Mirage_crypto_ec.P256.Dsa.pub_of_octets sec1
                                with
                                | Ok pub ->
                                    Ok (Some { kid; alg; key = `P256 pub })
                                | Error _ -> Error "Invalid P-256 JWK point")
                            | Error msg, _ | _, Error msg -> Error msg)
                        | Error msg, _ | _, Error msg ->
                            Error ("Invalid EC base64url: " ^ msg))
                    | _ -> Error "EC JWK missing x or y")
                | Some "P-384" ->
                    Ok
                      (Option.map
                         (fun pub -> { kid; alg; key = `P384 pub })
                         (parse_p384 fields))
                | _ -> Ok None)
            | Some "OKP" -> (
                match assoc_string fields "crv" with
                | Some "Ed25519" -> (
                    match assoc_string fields "x" with
                    | Some x_b64 -> (
                        match b64url_decode x_b64 with
                        | Ok x_raw -> (
                            match
                              Mirage_crypto_ec.Ed25519.pub_of_octets x_raw
                            with
                            | Ok pub ->
                                Ok (Some { kid; alg; key = `Ed25519 pub })
                            | Error _ -> Error "Invalid Ed25519 JWK public key")
                        | Error msg -> Error ("Invalid OKP base64url: " ^ msg))
                    | None -> Error "OKP JWK missing x")
                | _ -> Ok None)
            | _ -> Ok None))
  | _ -> Error "Expected JSON object for JWK entry"

let parse_jwks_json = function
  | `Assoc fields -> (
      match List.assoc_opt "keys" fields with
      | Some (`List entries) ->
          let rec loop acc = function
            | [] -> Ok (List.rev acc)
            | item :: rest -> (
                match parse_single_jwk item with
                | Error _ as err -> err
                | Ok None -> loop acc rest
                | Ok (Some k) -> loop (k :: acc) rest)
          in
          loop [] entries
      | _ -> Error "JWKS JSON missing 'keys' array")
  | _ -> Error "Expected JSON object for JWKS"

(* JWS carries an ECDSA signature as r || s, each padded to the size of the
   curve order. Other lengths, including DER, are refused. *)
let split_ecdsa_signature ~size signature =
  if String.length signature <> 2 * size then None
  else Some (String.sub signature 0 size, String.sub signature size size)

let verify_with_jwk ~alg ~signing_input ~signature (jwk : jwk) =
  let alg_compatible =
    match jwk.alg with None -> true | Some declared -> declared = alg
  in
  if not alg_compatible then false
  else
    match (alg, jwk.key) with
    | RS256, `Rsa pub -> (
        try
          Mirage_crypto_pk.Rsa.PKCS1.verify
            ~hashp:(function `SHA256 -> true | _ -> false)
            ~key:pub ~signature (`Message signing_input)
        with Mirage_crypto_pk.Rsa.Insufficient_key -> false)
    | ES256, `P256 pub -> (
        match split_ecdsa_signature ~size:32 signature with
        | None -> false
        | Some rs ->
            Digestif.SHA256.(digest_string signing_input |> to_raw_string)
            |> Mirage_crypto_ec.P256.Dsa.verify ~key:pub rs)
    | ES384, `P384 pub -> (
        match split_ecdsa_signature ~size:48 signature with
        | None -> false
        | Some rs ->
            Digestif.SHA384.(digest_string signing_input |> to_raw_string)
            |> Mirage_crypto_ec.P384.Dsa.verify ~key:pub rs)
    | EdDSA, `Ed25519 pub ->
        if String.length signature <> 64 then false
        else
          Mirage_crypto_ec.Ed25519.verify ~key:pub signature ~msg:signing_input
    | (RS256 | ES256 | ES384 | EdDSA), (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _)
      ->
        false

let json_float_opt = function
  | `Float f -> Some f
  | `Int n -> Some (float_of_int n)
  | `Intlit s -> Float.of_string_opt s
  | _ -> None

let verify_id_token ~jwks ~expected_issuer ~expected_audience ~expected_nonce
    ~now_s ?(clock_skew_s = 60.0) token =
  match String.split_on_char '.' token with
  | [ header_b64; payload_b64; sig_b64 ] -> (
      if
        String.length header_b64 = 0
        || String.length payload_b64 = 0
        || String.length sig_b64 = 0
      then Error (Malformed_jwt "Empty JWT segment")
      else
        match
          ( b64url_decode header_b64,
            b64url_decode payload_b64,
            b64url_decode sig_b64 )
        with
        | Error msg, _, _ -> Error (Malformed_jwt ("Invalid header: " ^ msg))
        | _, Error msg, _ -> Error (Malformed_jwt ("Invalid payload: " ^ msg))
        | _, _, Error msg -> Error (Malformed_jwt ("Invalid signature: " ^ msg))
        | Ok header_raw, Ok payload_raw, Ok signature -> (
            let header_json_res =
              try Ok (Yojson.Safe.from_string header_raw)
              with Yojson.Json_error msg ->
                Error (Malformed_jwt ("Header JSON error: " ^ msg))
            in
            let payload_json_res =
              try Ok (Yojson.Safe.from_string payload_raw)
              with Yojson.Json_error msg ->
                Error (Malformed_jwt ("Payload JSON error: " ^ msg))
            in
            match (header_json_res, payload_json_res) with
            | (Error _ as err), _ | _, (Error _ as err) -> err
            | Ok (`Assoc hdr_fields), Ok (`Assoc pay_fields as raw_payload) -> (
                match assoc_string hdr_fields "alg" with
                | None -> Error (Forbidden_algorithm "<missing>")
                | Some raw_alg -> (
                    match alg_of_string raw_alg with
                    | None -> Error (Forbidden_algorithm raw_alg)
                    | Some alg -> (
                        let kid = assoc_string hdr_fields "kid" in
                        let candidates =
                          match kid with
                          | Some k ->
                              List.filter (fun (j : jwk) -> j.kid = Some k) jwks
                          | None -> jwks
                        in
                        if candidates = [] then Error (Unknown_kid kid)
                        else
                          let signing_input = header_b64 ^ "." ^ payload_b64 in
                          let sig_ok =
                            List.exists
                              (verify_with_jwk ~alg ~signing_input ~signature)
                              candidates
                          in
                          if not sig_ok then Error Invalid_signature
                          else
                            match
                              ( assoc_string pay_fields "iss",
                                assoc_string pay_fields "sub",
                                List.assoc_opt "aud" pay_fields,
                                Option.bind
                                  (List.assoc_opt "exp" pay_fields)
                                  json_float_opt )
                            with
                            | None, _, _, _ -> Error (Missing_claim "iss")
                            | _, None, _, _ -> Error (Missing_claim "sub")
                            | _, Some s, _, _
                              when String.length (String.trim s) = 0 ->
                                Error (Missing_claim "sub")
                            | _, _, None, _ -> Error (Missing_claim "aud")
                            | _, _, _, None -> Error (Missing_claim "exp")
                            | Some iss, Some sub, Some aud_json, Some exp -> (
                                if not (String.equal iss expected_issuer) then
                                  Error
                                    (Issuer_mismatch
                                       {
                                         expected = expected_issuer;
                                         actual = iss;
                                       })
                                else
                                  let aud_list_res =
                                    match aud_json with
                                    | `String s -> Ok [ s ]
                                    | `List items ->
                                        let strs =
                                          List.filter_map
                                            (function
                                              | `String s -> Some s | _ -> None)
                                            items
                                        in
                                        if List.length strs = List.length items
                                        then Ok strs
                                        else
                                          Error
                                            (Malformed_jwt
                                               "aud array must contain strings")
                                    | _ ->
                                        Error
                                          (Malformed_jwt
                                             "aud must be string or string list")
                                  in
                                  match aud_list_res with
                                  | Error _ as err -> err
                                  | Ok aud -> (
                                      if
                                        not
                                          (List.exists
                                             (String.equal expected_audience)
                                             aud)
                                      then
                                        Error
                                          (Audience_mismatch
                                             {
                                               expected = expected_audience;
                                               actual = aud;
                                             })
                                      else
                                        let azp =
                                          assoc_string pay_fields "azp"
                                        in
                                        let azp_ok =
                                          match (aud, azp) with
                                          | [ _ ], None -> true
                                          | _, Some a ->
                                              String.equal a expected_audience
                                          | _, None -> false
                                        in
                                        if not azp_ok then
                                          Error
                                            (Azp_mismatch
                                               {
                                                 expected = expected_audience;
                                                 actual = azp;
                                               })
                                        else if now_s > exp +. clock_skew_s then
                                          Error
                                            (Token_expired { exp; now = now_s })
                                        else
                                          let nbf_opt =
                                            Option.bind
                                              (List.assoc_opt "nbf" pay_fields)
                                              json_float_opt
                                          in
                                          let iat_opt =
                                            Option.bind
                                              (List.assoc_opt "iat" pay_fields)
                                              json_float_opt
                                          in
                                          match nbf_opt with
                                          | Some nbf
                                            when now_s +. clock_skew_s < nbf ->
                                              Error
                                                (Token_not_yet_valid
                                                   { nbf; now = now_s })
                                          | _ -> (
                                              match iat_opt with
                                              | Some iat
                                                when iat -. clock_skew_s > now_s
                                                ->
                                                  Error
                                                    (Token_not_yet_valid
                                                       {
                                                         nbf = iat;
                                                         now = now_s;
                                                       })
                                              | _ -> (
                                                  let nonce =
                                                    assoc_string pay_fields
                                                      "nonce"
                                                  in
                                                  match nonce with
                                                  | Some actual_nonce
                                                    when Pkce
                                                         .constant_time_equal
                                                           expected_nonce
                                                           actual_nonce ->
                                                      let email_verified =
                                                        match
                                                          List.assoc_opt
                                                            "email_verified"
                                                            pay_fields
                                                        with
                                                        | Some (`Bool true) ->
                                                            true
                                                        | _ -> false
                                                      in
                                                      Ok
                                                        {
                                                          iss;
                                                          sub;
                                                          aud;
                                                          exp;
                                                          iat = iat_opt;
                                                          nonce;
                                                          email =
                                                            assoc_string
                                                              pay_fields "email";
                                                          email_verified;
                                                          name =
                                                            assoc_string
                                                              pay_fields "name";
                                                          picture =
                                                            assoc_string
                                                              pay_fields
                                                              "picture";
                                                          raw = raw_payload;
                                                        }
                                                  | _ -> Error Nonce_mismatch)))
                                ))))
            | _ ->
                Error (Malformed_jwt "Header and payload must be JSON objects"))
      )
  | _ ->
      Error (Malformed_jwt "JWT must consist of exactly 3 dot-separated parts")

module For_tests = struct
  let verify_signature = verify_with_jwk
end
