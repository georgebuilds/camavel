(* MIT License. Pure-OCaml RS256/ES256/ES384/EdDSA JWKS and OIDC ID-token verifier. *)

type alg = RS256 | ES256 | ES384 | EdDSA

module Policy = struct
  type t = alg list

  (* Written out on purpose: a new algorithm is not accepted from every provider
     until someone adds it here. *)
  let default = [ RS256; ES256; ES384; EdDSA ]
  let of_algs = function [] -> Error `Empty | algs -> Ok algs
  let allows t alg = List.mem alg t
end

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

(* [None] when the member is present but is not a string, so that a malformed
   value is not mistaken for an absent one. *)
let optional_string fields key =
  match List.assoc_opt key fields with
  | None -> Some None
  | Some (`String s) -> Some (Some s)
  | Some _ -> None

(* RFC 7518 section 3.3 *)
let rsa_min_bits = 2048

let rsa_long_enough (pub : Mirage_crypto_pk.Rsa.pub) =
  Z.numbits pub.n >= rsa_min_bits

let ( let* ) = Option.bind
let require condition = if condition then Some () else None

let decoded_member fields name =
  let* encoded = assoc_string fields name in
  Result.to_option (b64url_decode encoded)

let parse_rsa fields =
  let* n = decoded_member fields "n" in
  let* e = decoded_member fields "e" in
  let* pub =
    Mirage_crypto_pk.Rsa.pub ~e:(z_of_big_endian_bytes e)
      ~n:(z_of_big_endian_bytes n)
    |> Result.to_option
  in
  let* () = require (rsa_long_enough pub) in
  Some pub

(* The uncompressed SEC 1 form of the point in "x" and "y". *)
let ec_point ~size fields =
  let coordinate name =
    let* raw = decoded_member fields name in
    Result.to_option (pad_left ~size raw)
  in
  let* x = coordinate "x" in
  let* y = coordinate "y" in
  Some ("\x04" ^ x ^ y)

let parse_key fields =
  match (assoc_string fields "kty", assoc_string fields "crv") with
  | Some "RSA", _ -> Option.map (fun pub -> `Rsa pub) (parse_rsa fields)
  | Some "EC", Some "P-256" ->
      let* point = ec_point ~size:32 fields in
      Mirage_crypto_ec.P256.Dsa.pub_of_octets point
      |> Result.to_option
      |> Option.map (fun pub -> `P256 pub)
  | Some "EC", Some "P-384" ->
      let* point = ec_point ~size:48 fields in
      Mirage_crypto_ec.P384.Dsa.pub_of_octets point
      |> Result.to_option
      |> Option.map (fun pub -> `P384 pub)
  | Some "OKP", Some "Ed25519" ->
      let* raw = decoded_member fields "x" in
      Mirage_crypto_ec.Ed25519.pub_of_octets raw
      |> Result.to_option
      |> Option.map (fun pub -> `Ed25519 pub)
  | _ -> None

let key_ops_allow_verify fields =
  match List.assoc_opt "key_ops" fields with
  | None -> true
  | Some (`List ops) ->
      List.for_all (function `String _ -> true | _ -> false) ops
      && List.mem (`String "verify") ops
  | Some _ -> false

(* The key type and curve that each algorithm needs (RFC 7518 section 3.1, RFC
   8037 section 3.1). *)
let key_fits_alg alg key =
  match (alg, key) with
  | RS256, `Rsa _ | ES256, `P256 _ | ES384, `P384 _ | EdDSA, `Ed25519 _ -> true
  | (RS256 | ES256 | ES384 | EdDSA), (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _)
    ->
      false

(* [None] for a key that cannot verify a token here, whether it is malformed,
   too weak, or meant for something else. *)
let parse_single_jwk = function
  | `Assoc fields ->
      let* use = optional_string fields "use" in
      let* () = require (Option.value ~default:"sig" use = "sig") in
      let* () = require (key_ops_allow_verify fields) in
      let* kid = optional_string fields "kid" in
      let* declared = optional_string fields "alg" in
      let* alg =
        match declared with
        | None -> Some None
        | Some name -> Option.map Option.some (alg_of_string name)
      in
      let* key = parse_key fields in
      let* () =
        require
          (Option.fold ~none:true ~some:(fun alg -> key_fits_alg alg key) alg)
      in
      Some { kid; alg; key }
  | _ -> None

let parse_jwks_json = function
  | `Assoc fields -> (
      match List.assoc_opt "keys" fields with
      | Some (`List entries) -> Ok (List.filter_map parse_single_jwk entries)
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
    | RS256, `Rsa pub when rsa_long_enough pub -> (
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
    ~now_s ?(clock_skew_s = 60.0) ?(policy = Policy.default) token =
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
                    | Some alg when not (Policy.allows policy alg) ->
                        Error (Forbidden_algorithm raw_alg)
                    (* Camavel does not implement any critical extension, so each
                       one is unknown (RFC 7515 section 4.1.11). An empty or
                       malformed "crit" is invalid as well. *)
                    | Some _ when List.mem_assoc "crit" hdr_fields ->
                        Error
                          (Malformed_jwt
                             "Unsupported critical header (\"crit\")")
                    | Some _ when optional_string hdr_fields "kid" = None ->
                        Error (Malformed_jwt "\"kid\" must be a string")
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
