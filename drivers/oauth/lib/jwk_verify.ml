(* MIT License. Pure-OCaml RS256/PS256/ES256/ES384/EdDSA JWKS and OIDC ID-token verifier. *)

type alg =
  | RS256
  | PS256
  | ES256
  | ES384
  | EdDSA
  | ML_DSA_44
  | ML_DSA_65
  | ML_DSA_87

let alg_of_string = function
  | "RS256" -> Some RS256
  | "PS256" -> Some PS256
  | "ES256" -> Some ES256
  | "ES384" -> Some ES384
  (* RFC 9864 replaces the name "EdDSA" with "Ed25519". Only Ed25519 keys are
     supported, so both names mean the same key and signature here. *)
  | "EdDSA" | "Ed25519" -> Some EdDSA
  | "ML-DSA-44" -> Some ML_DSA_44
  | "ML-DSA-65" -> Some ML_DSA_65
  | "ML-DSA-87" -> Some ML_DSA_87
  | _ -> None

type ml_dsa = { name : string; public_key_size : int; signature_size : int }

(* FIPS 204 table 2, repeated in RFC 9964 section 5. [None] means that Camavel
   verifies the algorithm itself. *)
let ml_dsa = function
  | ML_DSA_44 ->
      Some { name = "ML-DSA-44"; public_key_size = 1312; signature_size = 2420 }
  | ML_DSA_65 ->
      Some { name = "ML-DSA-65"; public_key_size = 1952; signature_size = 3309 }
  | ML_DSA_87 ->
      Some { name = "ML-DSA-87"; public_key_size = 2592; signature_size = 4627 }
  | RS256 | PS256 | ES256 | ES384 | EdDSA -> None

module Policy = struct
  type t = alg list

  (* Written out on purpose: a new algorithm is not accepted from every provider
     until someone adds it here. *)
  let default = [ RS256; ES256; ES384; EdDSA ]
  let of_algs = function [] -> Error `Empty | algs -> Ok algs
  let allows t alg = List.mem alg t
  let equal a b = List.sort_uniq compare a = List.sort_uniq compare b
end

module External_verifier = struct
  type t = {
    alg : alg;
    verify : public_key:string -> signature:string -> message:string -> bool;
  }

  let make ~alg ~verify =
    match alg_of_string alg with
    | Some alg when Option.is_some (ml_dsa alg) -> Ok { alg; verify }
    | Some _ -> Error `Reserved_algorithm
    | None when alg = "none" || String.starts_with ~prefix:"HS" alg ->
        Error `Reserved_algorithm
    | None -> Error `Unsupported_algorithm

  let alg t = t.alg

  (* Two verifiers for one algorithm could disagree, so neither is used. *)
  let find verifiers alg =
    match List.filter (fun t -> t.alg = alg) verifiers with
    | [ verifier ] -> Some verifier
    | [] | _ :: _ :: _ -> None

  (* An exception must not accept a token or end the request. Cancellation, an
     interrupt, and exhausted memory or stack are not results of the
     verification, and trying the next key could hide them. *)
  let run t ~public_key ~signature ~message =
    try t.verify ~public_key ~signature ~message with
    | (Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow | Sys.Break) as
      exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        Printexc.raise_with_backtrace exn backtrace
    | _ -> false
end

type jwk = {
  kid : string option;
  alg : alg option;
  key :
    [ `Rsa of Mirage_crypto_pk.Rsa.pub
    | `P256 of Mirage_crypto_ec.P256.Dsa.pub
    | `P384 of Mirage_crypto_ec.P384.Dsa.pub
    | `Ed25519 of Mirage_crypto_ec.Ed25519.pub
    | `Akp of string ];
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
  | Untrusted_audience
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
  | Untrusted_audience ->
      Format.pp_print_string fmt
        "JWT names an untrusted audience. If you trust every audience that \
         this provider adds, list them in its trusted_audiences \
         (OAUTH_GOOGLE_TRUSTED_AUDIENCES for Provider.decode_google)"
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

let repeats_a_member fields =
  let names = List.map fst fields in
  List.compare_lengths (List.sort_uniq String.compare names) names <> 0

let ( let* ) = Result.bind
let require reason condition = if condition then Ok () else Error reason

let decoded_member ~malformed fields name =
  match Option.map b64url_decode (assoc_string fields name) with
  | Some (Ok raw) -> Ok raw
  | Some (Error _) | None -> Error malformed

(* Every reason is a fixed text, so that an error cannot repeat what a provider
   put in its key set. *)
let parse_rsa fields =
  let malformed = "malformed RSA key" in
  let* n = decoded_member ~malformed fields "n" in
  let* e = decoded_member ~malformed fields "e" in
  let* pub =
    Mirage_crypto_pk.Rsa.pub ~e:(z_of_big_endian_bytes e)
      ~n:(z_of_big_endian_bytes n)
    |> Result.map_error (fun (`Msg _) -> malformed)
  in
  let* () = require "RSA key shorter than 2048 bits" (rsa_long_enough pub) in
  Ok pub

(* [pub_of_octets] reads the uncompressed SEC 1 form of the point. *)
let parse_ec ~malformed ~size pub_of_octets fields =
  let coordinate name =
    let* raw = decoded_member ~malformed fields name in
    pad_left ~size raw |> Result.map_error (fun _ -> malformed)
  in
  let* x = coordinate "x" in
  let* y = coordinate "y" in
  pub_of_octets ("\x04" ^ x ^ y) |> Result.map_error (fun _ -> malformed)

let alg_misfit = "key with an alg that does not fit its type or curve"

(* RFC 9964 section 3: an AKP key needs an "alg", and a public one must not
   contain "priv". *)
let parse_akp ~alg fields =
  let* alg = Option.to_result ~none:"AKP key without an alg" alg in
  let* { public_key_size; _ } =
    Option.to_result ~none:alg_misfit (ml_dsa alg)
  in
  let* () =
    require "AKP key that contains a private key"
      (not (List.mem_assoc "priv" fields))
  in
  let* raw = decoded_member ~malformed:"malformed AKP key" fields "pub" in
  let* () =
    require "AKP key with a wrong length for its alg"
      (String.length raw = public_key_size)
  in
  Ok raw

let parse_key ~alg fields =
  match (assoc_string fields "kty", assoc_string fields "crv") with
  | Some "RSA", _ -> parse_rsa fields |> Result.map (fun pub -> `Rsa pub)
  | Some "EC", Some "P-256" ->
      parse_ec ~malformed:"malformed P-256 key" ~size:32
        (fun raw -> Mirage_crypto_ec.P256.Dsa.pub_of_octets raw)
        fields
      |> Result.map (fun pub -> `P256 pub)
  | Some "EC", Some "P-384" ->
      parse_ec ~malformed:"malformed P-384 key" ~size:48
        (fun raw -> Mirage_crypto_ec.P384.Dsa.pub_of_octets raw)
        fields
      |> Result.map (fun pub -> `P384 pub)
  | Some "OKP", Some "Ed25519" ->
      let malformed = "malformed Ed25519 key" in
      let* raw = decoded_member ~malformed fields "x" in
      Mirage_crypto_ec.Ed25519.pub_of_octets raw
      |> Result.map_error (fun _ -> malformed)
      |> Result.map (fun pub -> `Ed25519 pub)
  | Some "AKP", _ -> parse_akp ~alg fields |> Result.map (fun pub -> `Akp pub)
  | _ -> Error "key with an unsupported type or curve"

(* RFC 7517 section 4.3: the values must not repeat and must agree with "use".
   Without "use", other operations next to "verify" are only discouraged. *)
let key_ops_allow_verify ~use fields =
  let for_encryption = function
    | `String
        ( "encrypt" | "decrypt" | "wrapKey" | "unwrapKey" | "deriveKey"
        | "deriveBits" ) ->
        true
    | _ -> false
  in
  match List.assoc_opt "key_ops" fields with
  | None -> true
  | Some (`List ops) ->
      List.for_all (function `String _ -> true | _ -> false) ops
      && List.mem (`String "verify") ops
      && List.compare_lengths (List.sort_uniq compare ops) ops = 0
      && not (use = Some "sig" && List.exists for_encryption ops)
  | Some _ -> false

(* The key type and curve that each algorithm needs (RFC 7518 section 3.1, RFC
   8037 section 3.1, RFC 9864 section 2.2, RFC 9964 section 5). *)
let key_fits_alg alg key =
  match (alg, key) with
  | (RS256 | PS256), `Rsa _
  | ES256, `P256 _
  | ES384, `P384 _
  | EdDSA, `Ed25519 _
  | (ML_DSA_44 | ML_DSA_65 | ML_DSA_87), `Akp _ ->
      true
  | ( (RS256 | PS256 | ES256 | ES384 | EdDSA | ML_DSA_44 | ML_DSA_65 | ML_DSA_87),
      (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _ | `Akp _) ) ->
      false

(* RFC 8725 section 3.1: a key is used with one algorithm only. An RSA key fits
   two, so a policy that allows both needs the provider to say which one each key
   is for. The modulus identifies the key, whatever its [kid]. *)
let rsa_alg_conflict ~policy (jwks : jwks) (jwk : jwk) =
  let same_modulus (pub : Mirage_crypto_pk.Rsa.pub) (other : jwk) =
    match other.key with
    | `Rsa other -> Z.equal other.n pub.n
    | `P256 _ | `P384 _ | `Ed25519 _ | `Akp _ -> false
  in
  match (jwk.key, jwk.alg) with
  | `Rsa _, None when Policy.(allows policy RS256 && allows policy PS256) ->
      Some "RSA key without an alg, but the policy allows RS256 and PS256"
  | `Rsa pub, Some alg
    when Policy.(allows policy RS256 && allows policy PS256)
         && List.exists
              (fun (other : jwk) ->
                same_modulus pub other
                && Option.fold ~none:false ~some:(( <> ) alg) other.alg)
              jwks ->
      Some "RSA key published for more than one algorithm"
  | (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _ | `Akp _), _ -> None

(* Why a policy does not use a key that could be read. *)
let excluded_by_policy ~policy jwks (jwk : jwk) =
  match (jwk.key, jwk.alg) with
  | `Akp _, Some alg when Policy.allows policy alg -> None
  | `Akp _, _ -> Some "AKP key with an alg that the policy does not allow"
  | (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _), _ ->
      rsa_alg_conflict ~policy jwks jwk

module Key_set = struct
  type skipped = { kid : string option; reason : string }
  type t = { usable : jwks; skipped : skipped list }

  let member_or reason = Option.to_result ~none:reason

  let parse_jwk fields =
    let* () =
      require "key that repeats a JSON member" (not (repeats_a_member fields))
    in
    let* use =
      optional_string fields "use" |> member_or "key with a use other than sig"
    in
    let* () =
      require "key with a use other than sig"
        (Option.value ~default:"sig" use = "sig")
    in
    let* () =
      require "key with unsuitable key_ops" (key_ops_allow_verify ~use fields)
    in
    let* kid =
      optional_string fields "kid"
      |> member_or "key with a kid that is not a string"
    in
    let unsupported = "key with an unsupported alg" in
    let* declared = optional_string fields "alg" |> member_or unsupported in
    let* alg =
      match declared with
      | None -> Ok None
      | Some name ->
          alg_of_string name |> Option.map Option.some |> member_or unsupported
    in
    let* key = parse_key ~alg fields in
    let* () =
      require alg_misfit
        (Option.fold ~none:true ~some:(fun alg -> key_fits_alg alg key) alg)
    in
    Ok { kid; alg; key }

  let parse_entry = function
    | `Assoc fields ->
        parse_jwk fields
        |> Result.map_error (fun reason ->
            let kid =
              match List.filter (fun (name, _) -> name = "kid") fields with
              | [ (_, `String kid) ] -> Some kid
              | _ -> None
            in
            { kid; reason })
    | _ -> Error { kid = None; reason = "entry that is not an object" }

  let of_json = function
    | `Assoc fields when repeats_a_member fields ->
        Error "JWKS JSON repeats a member"
    | `Assoc fields -> (
        match List.assoc_opt "keys" fields with
        | Some (`List entries) ->
            let usable, skipped =
              List.partition_map
                (fun entry ->
                  match parse_entry entry with
                  | Ok key -> Left key
                  | Error skipped -> Right skipped)
                entries
            in
            Ok { usable; skipped }
        | _ -> Error "JWKS JSON missing 'keys' array")
    | _ -> Error "Expected JSON object for JWKS"

  let for_policy policy { usable; skipped } =
    let usable, conflicts =
      List.partition_map
        (fun (jwk : jwk) ->
          match excluded_by_policy ~policy usable jwk with
          | None -> Left jwk
          | Some reason -> Right { kid = jwk.kid; reason })
        usable
    in
    { usable; skipped = skipped @ conflicts }
end

let parse_jwks_json json =
  Result.map (fun (set : Key_set.t) -> set.usable) (Key_set.of_json json)

(* JWS carries an ECDSA signature as r || s, each padded to the size of the
   curve order. Other lengths, including DER, are refused. *)
let split_ecdsa_signature ~size signature =
  if String.length signature <> 2 * size then None
  else Some (String.sub signature 0 size, String.sub signature size size)

(* RFC 7518 section 3.5: SHA-256 is also the MGF1 hash, and the salt is as long
   as the hash. Any other salt length is refused. *)
module Pss_sha256 = Mirage_crypto_pk.Rsa.PSS (Digestif.SHA256)

(* RFC 8017 section 8.1.2: the encoded message has one bit less than the modulus.
   With a modulus of 8k + 1 bits it is a byte shorter than the signature, and
   mirage-crypto drops the extra byte of the RSA result without a check. *)
let pss_result_fits (pub : Mirage_crypto_pk.Rsa.pub) signature =
  let encoded_bits = Z.numbits pub.n - 1 in
  encoded_bits mod 8 <> 0
  || String.length signature = (encoded_bits / 8) + 1
     && Z.numbits Z.(powm (z_of_big_endian_bytes signature) pub.e pub.n)
        <= encoded_bits

(* mirage-crypto-pk before 2.3.0 raises [Invalid_argument] for the signature
   values 0 and 1. *)
let false_if_refused verify =
  try verify ()
  with Mirage_crypto_pk.Rsa.Insufficient_key | Invalid_argument _ -> false

let declares_or_omits alg (jwk : jwk) =
  match (jwk.alg, jwk.key) with
  | Some declared, _ -> declared = alg
  | None, `Akp _ -> false
  | None, (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _) -> true

(* The key set parser checks the sizes too, but a caller can build a [jwk]. The
   other key types cannot hold a key of a wrong size. *)
let has_valid_size alg (jwk : jwk) =
  match jwk.key with
  | `Rsa pub -> rsa_long_enough pub
  | `Akp public_key ->
      Option.fold ~none:false
        ~some:(fun { public_key_size; _ } ->
          String.length public_key = public_key_size)
        (ml_dsa alg)
  | `P256 _ | `P384 _ | `Ed25519 _ -> true

let can_verify alg jwk =
  key_fits_alg alg jwk.key && declares_or_omits alg jwk
  && has_valid_size alg jwk

let verify_with_jwk ?(external_verifiers = []) ~alg ~signing_input ~signature
    (jwk : jwk) =
  if not (can_verify alg jwk) then false
  else
    match (alg, jwk.key) with
    | RS256, `Rsa pub ->
        false_if_refused (fun () ->
            Mirage_crypto_pk.Rsa.PKCS1.verify
              ~hashp:(function `SHA256 -> true | _ -> false)
              ~key:pub ~signature (`Message signing_input))
    | PS256, `Rsa pub ->
        pss_result_fits pub signature
        && false_if_refused (fun () ->
            Pss_sha256.verify ~slen:Digestif.SHA256.digest_size ~key:pub
              ~signature (`Message signing_input))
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
    | (ML_DSA_44 | ML_DSA_65 | ML_DSA_87), `Akp public_key -> (
        match (ml_dsa alg, External_verifier.find external_verifiers alg) with
        | Some { signature_size; _ }, Some verifier ->
            String.length signature = signature_size
            && External_verifier.run verifier ~public_key ~signature
                 ~message:signing_input
        | _, None | None, _ -> false)
    | ( ( RS256 | PS256 | ES256 | ES384 | EdDSA | ML_DSA_44 | ML_DSA_65
        | ML_DSA_87 ),
        (`Rsa _ | `P256 _ | `P384 _ | `Ed25519 _ | `Akp _) ) ->
        false

let json_float_opt = function
  | `Float f -> Some f
  | `Int n -> Some (float_of_int n)
  | `Intlit s -> Float.of_string_opt s
  | _ -> None

type token = {
  alg : alg;
  kid : string option;
  claims : (string * Yojson.Safe.t) list;
  signing_input : string;
  signature : string;
}

(* Everything that can be decided about a token without a key. *)
let read_token ~policy token =
  let malformed message = Error (Malformed_jwt message) in
  let decode part encoded =
    b64url_decode encoded
    |> Result.map_error (fun msg ->
        Malformed_jwt (Printf.sprintf "Invalid %s: %s" part msg))
  in
  let parse_object part raw =
    match Yojson.Safe.from_string raw with
    | exception Yojson.Json_error msg ->
        malformed (Printf.sprintf "%s JSON error: %s" part msg)
    | `Assoc fields -> Ok fields
    | _ -> malformed "Header and payload must be JSON objects"
  in
  match String.split_on_char '.' token with
  | [ ""; _; _ ] | [ _; ""; _ ] | [ _; _; "" ] -> malformed "Empty JWT segment"
  | [ header_b64; payload_b64; signature_b64 ] -> (
      let* header_raw = decode "header" header_b64 in
      let* payload_raw = decode "payload" payload_b64 in
      let* signature = decode "signature" signature_b64 in
      let* header = parse_object "Header" header_raw in
      let* claims = parse_object "Payload" payload_raw in
      (* Readers disagree about which of two equal names counts. *)
      if repeats_a_member header then
        malformed "The header repeats a JSON member"
      else if repeats_a_member claims then
        malformed "The payload repeats a JSON member"
      else
        match assoc_string header "alg" with
        | None -> Error (Forbidden_algorithm "<missing>")
        | Some name -> (
            match alg_of_string name with
            | Some alg when Policy.allows policy alg -> (
                if
                  (* Camavel does not implement any critical extension, so each
                   one is unknown (RFC 7515 section 4.1.11). An empty or
                   malformed "crit" is invalid as well. *)
                  List.mem_assoc "crit" header
                then malformed "Unsupported critical header (\"crit\")"
                else
                  match optional_string header "kid" with
                  | None -> malformed "\"kid\" must be a string"
                  | Some kid ->
                      let signing_input = header_b64 ^ "." ^ payload_b64 in
                      Ok { alg; kid; claims; signing_input; signature })
            | Some _ | None -> Error (Forbidden_algorithm name)))
  | _ -> malformed "JWT must consist of exactly 3 dot-separated parts"

let precheck_token ?(policy = Policy.default) token =
  Result.map ignore (read_token ~policy token)

(* RFC 7517 section 4.5 recommends distinct key IDs, so a shared one is rare. The
   limit bounds the work for one token. *)
let max_keys_for_kid = 4

let verify_signature ~external_verifiers ~policy ~jwks
    { alg; kid; signing_input; signature; _ } =
  let candidates =
    match kid with
    | Some _ -> List.filter (fun (jwk : jwk) -> jwk.kid = kid) jwks
    | None -> jwks
  in
  if candidates = [] then Error (Unknown_kid kid)
  else
    let usable =
      List.to_seq candidates
      |> Seq.filter (fun (jwk : jwk) ->
          can_verify alg jwk
          && Option.is_none (excluded_by_policy ~policy jwks jwk))
    in
    (* Without a [kid], the token does not select a key, and a provider can have
       more keys than the limit. *)
    let tried =
      if Option.is_some kid then Seq.take max_keys_for_kid usable else usable
    in
    if
      Seq.exists
        (verify_with_jwk ~external_verifiers ~alg ~signing_input ~signature)
        tried
    then Ok ()
    else Error Invalid_signature

let verify_claims ~expected_issuer ~expected_audience ~trusted_audiences
    ~expected_nonce ~now_s ~clock_skew_s pay_fields =
  match
    ( assoc_string pay_fields "iss",
      assoc_string pay_fields "sub",
      List.assoc_opt "aud" pay_fields,
      Option.bind (List.assoc_opt "exp" pay_fields) json_float_opt )
  with
  | None, _, _, _ -> Error (Missing_claim "iss")
  | _, None, _, _ -> Error (Missing_claim "sub")
  | _, Some s, _, _ when String.length (String.trim s) = 0 ->
      Error (Missing_claim "sub")
  | _, _, None, _ -> Error (Missing_claim "aud")
  | _, _, _, None -> Error (Missing_claim "exp")
  | Some iss, Some sub, Some aud_json, Some exp -> (
      if not (String.equal iss expected_issuer) then
        Error (Issuer_mismatch { expected = expected_issuer; actual = iss })
      else
        let aud_list_res =
          match aud_json with
          | `String s -> Ok [ s ]
          | `List items ->
              let strs =
                List.filter_map
                  (function `String s -> Some s | _ -> None)
                  items
              in
              if List.length strs = List.length items then Ok strs
              else Error (Malformed_jwt "aud array must contain strings")
          | _ -> Error (Malformed_jwt "aud must be string or string list")
        in
        match aud_list_res with
        | Error _ as err -> err
        | Ok aud -> (
            if not (List.exists (String.equal expected_audience) aud) then
              Error
                (Audience_mismatch
                   { expected = expected_audience; actual = aud })
            else
              let azp = assoc_string pay_fields "azp" in
              let azp_ok =
                match (aud, azp) with
                | [ _ ], None -> true
                | _, Some a -> String.equal a expected_audience
                | _, None -> false
              in
              if not azp_ok then
                Error
                  (Azp_mismatch { expected = expected_audience; actual = azp })
              else if
                (* OpenID Connect Core section 3.1.3.7, step 3. *)
                not
                  (List.for_all
                     (fun audience ->
                       List.mem audience (expected_audience :: trusted_audiences))
                     aud)
              then Error Untrusted_audience
              else if now_s > exp +. clock_skew_s then
                Error (Token_expired { exp; now = now_s })
              else
                let nbf_opt =
                  Option.bind (List.assoc_opt "nbf" pay_fields) json_float_opt
                in
                let iat_opt =
                  Option.bind (List.assoc_opt "iat" pay_fields) json_float_opt
                in
                match nbf_opt with
                | Some nbf when now_s +. clock_skew_s < nbf ->
                    Error (Token_not_yet_valid { nbf; now = now_s })
                | _ -> (
                    match iat_opt with
                    | Some iat when iat -. clock_skew_s > now_s ->
                        Error (Token_not_yet_valid { nbf = iat; now = now_s })
                    | _ -> (
                        let nonce = assoc_string pay_fields "nonce" in
                        match nonce with
                        | Some actual_nonce
                          when Pkce.constant_time_equal expected_nonce
                                 actual_nonce ->
                            let email_verified =
                              match
                                List.assoc_opt "email_verified" pay_fields
                              with
                              | Some (`Bool true) -> true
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
                                email = assoc_string pay_fields "email";
                                email_verified;
                                name = assoc_string pay_fields "name";
                                picture = assoc_string pay_fields "picture";
                                raw = `Assoc pay_fields;
                              }
                        | _ -> Error Nonce_mismatch))))

let verify_id_token ~jwks ~expected_issuer ~expected_audience ~expected_nonce
    ~now_s ?(clock_skew_s = 60.0) ?(policy = Policy.default)
    ?(external_verifiers = []) ?(trusted_audiences = []) token =
  let* token = read_token ~policy token in
  let* () =
    match ml_dsa token.alg with
    | Some { name; _ }
      when Option.is_none (External_verifier.find external_verifiers token.alg)
      ->
        Error (Forbidden_algorithm name)
    | Some _ | None -> Ok ()
  in
  let* () = verify_signature ~external_verifiers ~policy ~jwks token in
  verify_claims ~expected_issuer ~expected_audience ~trusted_audiences
    ~expected_nonce ~now_s ~clock_skew_s token.claims

module For_tests = struct
  let verify_signature = verify_with_jwk
end
