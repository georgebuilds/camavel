(* MIT License. Pure-OCaml AWS Signature Version 4 signing, presigning, and chunk signing. *)

type credentials = {
  access_key_id : string;
  secret_access_key : Camavel.Secret.t;
  session_token : Camavel.Secret.t option;
  region : string;
}

let pp_credentials fmt c =
  Format.fprintf fmt
    "{ access_key_id = %S; secret_access_key = %a; session_token = %a; region \
     = %S }"
    c.access_key_id Camavel.Secret.pp c.secret_access_key
    (Format.pp_print_option
       ~none:(fun f () -> Format.pp_print_string f "None")
       (fun f s -> Format.fprintf f "Some %a" Camavel.Secret.pp s))
    c.session_token c.region

type timestamp = { amz_date : string; date_stamp : string }

let timestamp_of_ptime pt =
  let (year, month, day), ((hour, min, sec), _tz) = Ptime.to_date_time pt in
  let date_stamp = Printf.sprintf "%04d%02d%02d" year month day in
  let amz_date = Printf.sprintf "%sT%02d%02d%02dZ" date_stamp hour min sec in
  { amz_date; date_stamp }

let timestamp_of_epoch_s epoch_s =
  if not (Float.is_finite epoch_s) then
    Error "Timestamp epoch seconds must be finite"
  else
    match Ptime.of_float_s epoch_s with
    | Some pt -> Ok (timestamp_of_ptime pt)
    | None -> Error (Printf.sprintf "Timestamp out of Ptime range: %g" epoch_s)

type payload_hash =
  | Signed_sha256 of string
  | Unsigned_payload
  | Streaming_aws4_hmac_sha256

let payload_hash_to_header_value = function
  | Signed_sha256 hex -> hex
  | Unsigned_payload -> "UNSIGNED-PAYLOAD"
  | Streaming_aws4_hmac_sha256 -> "STREAMING-AWS4-HMAC-SHA256-PAYLOAD"

let sha256_hex data =
  Digestif.SHA256.digest_string data |> Digestif.SHA256.to_hex

let empty_sha256_hex =
  "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

let hmac_sha256_raw ~key data =
  Digestif.SHA256.hmac_string ~key data |> Digestif.SHA256.to_raw_string

let hmac_sha256_hex ~key data =
  Digestif.SHA256.hmac_string ~key data |> Digestif.SHA256.to_hex

let is_unreserved ~encode_slash c =
  match c with
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true
  | '/' -> not encode_slash
  | _ -> false

let hex_digit n =
  if n < 10 then Char.chr (Char.code '0' + n)
  else Char.chr (Char.code 'A' + n - 10)

let uri_encode ~encode_slash s =
  let len = String.length s in
  let buf = Buffer.create (len + (len / 4)) in
  for i = 0 to len - 1 do
    let c = s.[i] in
    if is_unreserved ~encode_slash c then Buffer.add_char buf c
    else
      let code = Char.code c in
      Buffer.add_char buf '%';
      Buffer.add_char buf (hex_digit (code lsr 4));
      Buffer.add_char buf (hex_digit (code land 0x0f))
  done;
  Buffer.contents buf

let canonical_uri_of_path raw_path =
  if raw_path = "" then "/"
  else
    let with_slash = if raw_path.[0] = '/' then raw_path else "/" ^ raw_path in
    uri_encode ~encode_slash:false with_slash

let canonical_query_string params =
  params
  |> List.map (fun (k, v) ->
      (uri_encode ~encode_slash:true k, uri_encode ~encode_slash:true v))
  |> List.sort (fun (k1, v1) (k2, v2) ->
      let c = String.compare k1 k2 in
      if c <> 0 then c else String.compare v1 v2)
  |> List.map (fun (k, v) -> k ^ "=" ^ v)
  |> String.concat "&"

let normalize_header_value v =
  let len = String.length v in
  let buf = Buffer.create len in
  let rec skip_leading i =
    if i < len && (v.[i] = ' ' || v.[i] = '\t') then skip_leading (i + 1) else i
  in
  let rec find_end i =
    if i > 0 && (v.[i - 1] = ' ' || v.[i - 1] = '\t') then find_end (i - 1)
    else i
  in
  let start = skip_leading 0 in
  let stop = find_end len in
  let rec loop i in_space =
    if i >= stop then ()
    else
      let c = v.[i] in
      if c = ' ' || c = '\t' then (
        if not in_space then Buffer.add_char buf ' ';
        loop (i + 1) true)
      else (
        Buffer.add_char buf c;
        loop (i + 1) false)
  in
  loop start false;
  Buffer.contents buf

let canonicalize_headers headers =
  let tbl : (string, string list) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun (k, v) ->
      let lk = String.lowercase_ascii (String.trim k) in
      if lk <> "" then
        let nv = normalize_header_value v in
        let existing = Option.value (Hashtbl.find_opt tbl lk) ~default:[] in
        Hashtbl.replace tbl lk (existing @ [ nv ]))
    headers;
  let pairs =
    Hashtbl.to_seq tbl |> List.of_seq
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let buf = Buffer.create 256 in
  List.iter
    (fun (k, vs) ->
      Buffer.add_string buf k;
      Buffer.add_char buf ':';
      Buffer.add_string buf (String.concat "," vs);
      Buffer.add_char buf '\n')
    pairs;
  let signed_headers = pairs |> List.map fst |> String.concat ";" in
  (Buffer.contents buf, signed_headers)

let credential_scope ~date_stamp ~region ~service =
  Printf.sprintf "%s/%s/%s/aws4_request" date_stamp region service

let derive_signing_key ~secret_access_key ~date_stamp ~region ~service =
  let raw_secret = Camavel.Secret.expose_for_crypto secret_access_key in
  let k_date = hmac_sha256_raw ~key:("AWS4" ^ raw_secret) date_stamp in
  let k_region = hmac_sha256_raw ~key:k_date region in
  let k_service = hmac_sha256_raw ~key:k_region service in
  hmac_sha256_raw ~key:k_service "aws4_request"

type signed_request = {
  canonical_request : string;
  string_to_sign : string;
  signature_hex : string;
  authorization_header : string;
  headers_to_send : (string * string) list;
}

let has_header_ci name headers =
  let target = String.lowercase_ascii name in
  List.exists
    (fun (k, _) -> String.equal (String.lowercase_ascii (String.trim k)) target)
    headers

let sign_request ~credentials ?(service = "s3") ~timestamp ~http_method
    ~raw_path ~query_params ~headers ~payload () =
  let payload_val = payload_hash_to_header_value payload in
  let extra = ref [] in
  if not (has_header_ci "x-amz-date" headers) then
    extra := ("x-amz-date", timestamp.amz_date) :: !extra;
  if not (has_header_ci "x-amz-content-sha256" headers) then
    extra := ("x-amz-content-sha256", payload_val) :: !extra;
  (match credentials.session_token with
  | Some tok when not (has_header_ci "x-amz-security-token" headers) ->
      extra :=
        ("x-amz-security-token", Camavel.Secret.expose_for_crypto tok) :: !extra
  | _ -> ());
  let all_headers = headers @ List.rev !extra in
  let canonical_uri = canonical_uri_of_path raw_path in
  let canonical_query = canonical_query_string query_params in
  let canonical_headers, signed_headers = canonicalize_headers all_headers in
  let canonical_request =
    String.concat "\n"
      [
        String.uppercase_ascii http_method;
        canonical_uri;
        canonical_query;
        canonical_headers;
        signed_headers;
        payload_val;
      ]
  in
  let scope =
    credential_scope ~date_stamp:timestamp.date_stamp ~region:credentials.region
      ~service
  in
  let string_to_sign =
    String.concat "\n"
      [
        "AWS4-HMAC-SHA256";
        timestamp.amz_date;
        scope;
        sha256_hex canonical_request;
      ]
  in
  let signing_key =
    derive_signing_key ~secret_access_key:credentials.secret_access_key
      ~date_stamp:timestamp.date_stamp ~region:credentials.region ~service
  in
  let signature_hex = hmac_sha256_hex ~key:signing_key string_to_sign in
  let authorization_header =
    Printf.sprintf
      "AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s"
      credentials.access_key_id scope signed_headers signature_hex
  in
  let headers_to_send =
    all_headers @ [ ("Authorization", authorization_header) ]
  in
  {
    canonical_request;
    string_to_sign;
    signature_hex;
    authorization_header;
    headers_to_send;
  }

type presigned_output = {
  url : string;
  canonical_request : string;
  string_to_sign : string;
  signature_hex : string;
  required_headers : (string * string) list;
}

let presign_request ~credentials ?(service = "s3") ~timestamp ~expires_in_s
    ~scheme ~host_header ~http_method ~raw_path ?(extra_query = [])
    ?(signed_headers = []) () =
  if expires_in_s < 1 || expires_in_s > 604_800 then
    Error (`Invalid_presign_ttl expires_in_s)
  else
    let required_headers =
      if has_header_ci "host" signed_headers then signed_headers
      else ("Host", host_header) :: signed_headers
    in
    let canonical_headers, signed_header_names =
      canonicalize_headers required_headers
    in
    let scope =
      credential_scope ~date_stamp:timestamp.date_stamp
        ~region:credentials.region ~service
    in
    let base_query =
      [
        ("X-Amz-Algorithm", "AWS4-HMAC-SHA256");
        ("X-Amz-Credential", credentials.access_key_id ^ "/" ^ scope);
        ("X-Amz-Date", timestamp.amz_date);
        ("X-Amz-Expires", string_of_int expires_in_s);
        ("X-Amz-SignedHeaders", signed_header_names);
      ]
      @ (match credentials.session_token with
        | Some tok ->
            [ ("X-Amz-Security-Token", Camavel.Secret.expose_for_crypto tok) ]
        | None -> [])
      @ extra_query
    in
    let canonical_uri = canonical_uri_of_path raw_path in
    let canonical_query = canonical_query_string base_query in
    let canonical_request =
      String.concat "\n"
        [
          String.uppercase_ascii http_method;
          canonical_uri;
          canonical_query;
          canonical_headers;
          signed_header_names;
          "UNSIGNED-PAYLOAD";
        ]
    in
    let string_to_sign =
      String.concat "\n"
        [
          "AWS4-HMAC-SHA256";
          timestamp.amz_date;
          scope;
          sha256_hex canonical_request;
        ]
    in
    let signing_key =
      derive_signing_key ~secret_access_key:credentials.secret_access_key
        ~date_stamp:timestamp.date_stamp ~region:credentials.region ~service
    in
    let signature_hex = hmac_sha256_hex ~key:signing_key string_to_sign in
    let url =
      Printf.sprintf "%s://%s%s?%s&X-Amz-Signature=%s"
        (String.lowercase_ascii scheme)
        host_header canonical_uri canonical_query signature_hex
    in
    Ok
      {
        url;
        canonical_request;
        string_to_sign;
        signature_hex;
        required_headers;
      }

let sign_chunk ~signing_key ~timestamp ~scope ~previous_signature_hex
    ~chunk_sha256_hex =
  let string_to_sign =
    String.concat "\n"
      [
        "AWS4-HMAC-SHA256-PAYLOAD";
        timestamp.amz_date;
        scope;
        previous_signature_hex;
        empty_sha256_hex;
        chunk_sha256_hex;
      ]
  in
  hmac_sha256_hex ~key:signing_key string_to_sign
